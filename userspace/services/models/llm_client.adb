-------------------------------------------------------------------------------
--  CuBit models.svc — Live llm.svc (Role 37) Ask/Pull Streaming Client
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.IPC;
with CuBit.Llm_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;

package body Llm_Client is
   package P    renames CuBit.Llm_Protocol;
   package HIPC renames CuBit.Handles.IPC;
   package ML   renames CuBit.Memory_Loans;
   use type Models.Nano_Usd;

   Window_Pages : constant Unsigned_64 := P.Minimum_Window_Bytes / ML.Page_Bytes;
   Window_Bytes : constant Natural     := P.Minimum_Window_Bytes;

   type Byte_Buffer is array (0 .. Window_Bytes - 1) of Unsigned_8;

   procedure Put_LE
     (Buf   : in out Byte_Buffer;
      Off   : Natural;
      Value : Unsigned_64;
      Width : Positive)
   is
      V : Unsigned_64 := Value;
   begin
      for I in 0 .. Width - 1 loop
         Buf (Off + I) := Unsigned_8 (V and 16#FF#);
         V := Shift_Right (V, 8);
      end loop;
   end Put_LE;

   function Get_LE
     (Buf   : Byte_Buffer;
      Off   : Natural;
      Width : Positive) return Unsigned_64
   is
      V : Unsigned_64 := 0;
   begin
      for I in reverse 0 .. Width - 1 loop
         V := Shift_Left (V, 8) or Unsigned_64 (Buf (Off + I));
      end loop;
      return V;
   end Get_LE;

   procedure Put_Str (Buf : in out Byte_Buffer; Off : Natural; S : String) is
   begin
      for I in S'Range loop
         Buf (Off + (I - S'First)) := Unsigned_8 (Character'Pos (S (I)));
      end loop;
   end Put_Str;

   procedure Set_Detail (Res : in out Exchange_Result; S : String) is
      N : constant Natural := Natural'Min (S'Length, Res.Detail'Length);
   begin
      Res.Detail := [others => ' '];
      if N > 0 then
         Res.Detail (1 .. N) := S (S'First .. S'First + N - 1);
      end if;
      Res.Detail_Len := N;
   end Set_Detail;

   procedure Ask_And_Stream
     (Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Result       : out Exchange_Result)
   is
      Mission    : constant String := "models.svc";
      Conv_Bytes : constant Natural := P.Block_Header_Bytes + User_Prompt'Length;
      Req_Bytes  : constant Natural :=
        P.Request_Header_Bytes + Model_Name'Length + Mission'Length
        + System_Text'Length + Conv_Bytes;
      Loan       : ML.Buffer := ML.Empty_Buffer;
      Loan_Ok    : Boolean := False;
      Msg        : Message;
      Tag        : MessageTag;
      Exchange   : Unsigned_64 := 0;
      Eff_Dead   : constant Unsigned_64 :=
        CuBit.Messages.Deadline_After (Unsigned_64 (Deadline_Ms));
   begin
      Result := (others => <>);

      if Req_Bytes > Window_Bytes
        or else Model_Name'Length > P.Maximum_Model_Bytes
      then
         Result.Status := Err_Request_Too_Large;
         Set_Detail (Result, "request exceeds 64 KiB window");
         return;
      end if;

      ML.Create_Mapped (Window_Pages, Loan, Loan_Ok);
      if not Loan_Ok then
         Result.Status := Err_No_Window;
         Set_Detail (Result, "cannot allocate 64 KiB loan window");
         return;
      end if;

      declare
         Win : Byte_Buffer with Import, Address => Loan.Base;
         Off : Natural := P.Request_Header_Bytes;
         Has_Ceil : constant Boolean := (Cost_Ceiling /= Models.Unlimited_Cost);
      begin
         --  Zero header + encode CuBit.Llm_Protocol Ask request.
         for I in 0 .. Req_Bytes - 1 loop
            Win (I) := 0;
         end loop;

         Put_LE (Win, P.Request_Max_Tokens_Offset, Unsigned_64 (Max_Tokens), 4);
         Put_LE (Win, P.Request_Deadline_Offset, Unsigned_64 (Deadline_Ms), 4);
         Put_LE (Win, P.Request_Ceiling_Kind_Offset,
                 (if Has_Ceil then Unsigned_64 (P.Ceiling_Kind'Enum_Rep (P.Nano_Usd))
                  else Unsigned_64 (P.Ceiling_Kind'Enum_Rep (P.Unlimited))), 1);
         Put_LE (Win, P.Request_Flags_Offset, 0, 1);
         Put_LE (Win, P.Request_Ceiling_Offset,
                 (if Has_Ceil then Unsigned_64 (Cost_Ceiling) else 0), 8);
         Put_LE (Win, P.Request_Model_Length_Offset, Unsigned_64 (Model_Name'Length), 4);
         Put_LE (Win, P.Request_Mission_Length_Offset, Unsigned_64 (Mission'Length), 4);
         Put_LE (Win, P.Request_System_Length_Offset, Unsigned_64 (System_Text'Length), 4);
         Put_LE (Win, P.Request_Tools_Length_Offset, 0, 4);
         Put_LE (Win, P.Request_Conversation_Length_Offset, Unsigned_64 (Conv_Bytes), 4);

         Put_Str (Win, Off, Model_Name);   Off := Off + Model_Name'Length;
         Put_Str (Win, Off, Mission);      Off := Off + Mission'Length;
         Put_Str (Win, Off, System_Text);  Off := Off + System_Text'Length;

         --  Single User Text_Block in conversation section.
         Put_LE (Win, Off + P.Block_Role_Offset, Unsigned_64 (P.Role'Enum_Rep (P.User)), 1);
         Put_LE (Win, Off + P.Block_Kind_Offset,
                 Unsigned_64 (P.Block_Kind'Enum_Rep (P.Text_Block)), 1);
         Put_LE (Win, Off + P.Block_Error_Offset, 0, 1);
         Put_LE (Win, Off + P.Block_A_Length_Offset, Unsigned_64 (User_Prompt'Length), 4);
         Put_LE (Win, Off + P.Block_B_Length_Offset, 0, 4);
         Put_LE (Win, Off + P.Block_C_Length_Offset, 0, 4);
         Put_Str (Win, Off + P.Block_Header_Bytes, User_Prompt);

         --  1. Submit Ask_Operation lending the writable window.
         Msg := NULL_MESSAGE;
         Msg.tag := (label => P.Ask_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (Req_Bytes), Unsigned_64 (Window_Bytes)];
         Tag := ML.Call_Lending (Endpoint, Msg, Loan, Writable => True, Deadline => Eff_Dead);

         if Tag.label /= P.Reply_OK then
            if Tag.label = P.Reply_Error
              and then Msg.words (0) in 1 .. Unsigned_64 (P.Refusal'Enum_Rep (P.Refusal'Last))
            then
               Result.Status := Err_Refused;
               for R in P.Refusal loop
                  if Unsigned_64 (P.Refusal'Enum_Rep (R)) = Msg.words (0) then
                     Set_Detail (Result, P.Name (R));
                     exit;
                  end if;
               end loop;
            else
               Result.Status := Err_Ipc_Failed;
               Set_Detail (Result, "llm.svc Ask IPC failed");
            end if;
            for I in 0 .. Req_Bytes - 1 loop
               Win (I) := 0;
            end loop;
            ML.Close (Loan);
            return;
         end if;

         Exchange := Msg.words (0);

         --  2. Stream Pull_Operation chunks until Reply_Done.
         loop
            Msg := NULL_MESSAGE;
            Msg.tag := (label => P.Pull_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [Exchange, Unsigned_64 (Window_Bytes), 0, 0];
            Tag := HIPC.Call (Endpoint, Msg, Eff_Dead);

            if Tag.label = P.Reply_Text then
               declare
                  Count : constant Natural :=
                    Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Window_Bytes)));
               begin
                  for I in 0 .. Count - 1 loop
                     exit when Result.Text_Len >= Result.Text'Last;
                     declare
                        C : constant Character := Character'Val (Win (I));
                     begin
                        Result.Text_Len := Result.Text_Len + 1;
                        Result.Text (Result.Text_Len) := (if C in ' ' .. '~' then C else ' ');
                     end;
                  end loop;
               end;

            elsif Tag.label = P.Reply_Content then
               null;

            elsif Tag.label = P.Reply_Done then
               declare
                  Stop_Byte : constant Unsigned_8 := Win (P.Summary_Stop_Offset);
                  Cost_U64  : constant Unsigned_64 := Get_LE (Win, P.Summary_Cost_Offset, 8);
                  Out_U64   : constant Unsigned_64 := Get_LE (Win, P.Summary_Output_Offset, 8);
               begin
                  Result.Cost_Nano_Usd := Models.Nano_Usd (Cost_U64);
                  Result.Output_Tokens :=
                    (if Out_U64 > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Out_U64));
                  if Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.End_Turn))
                    or else Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Max_Tokens))
                    or else Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Stop_Sequence))
                  then
                     Result.Status := Exchange_Ok;
                  else
                     Result.Status := Err_Remote_Error;
                     Set_Detail (Result, "stop=" & Unsigned_8'Image (Stop_Byte));
                  end if;
               end;
               exit;

            else
               Result.Status := Err_Ipc_Failed;
               Set_Detail (Result, "llm.svc Pull IPC failed");
               exit;
            end if;
         end loop;

         --  Scrub loaned window before closing.
         for I in 0 .. Natural'Min (Window_Bytes - 1, 4095) loop
            Win (I) := 0;
         end loop;
      end;

      ML.Close (Loan);
   end Ask_And_Stream;

end Llm_Client;
