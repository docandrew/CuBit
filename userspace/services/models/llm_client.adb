-------------------------------------------------------------------------------
--  CuBit models.svc — Live llm.svc (Role 37) Ask/Pull Streaming Client
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.IPC;
with CuBit.Llm_Protocol;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Waits;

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

   procedure Copy_Detail (Dst : out String; Dst_Len : out Natural; S : String) is
      N : constant Natural := Natural'Min (S'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := S (S'First .. S'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Detail;

   procedure Scrub_And_Close (Loan : in out ML.Buffer) is
   begin
      if ML.Ready (Loan) then
         declare
            Win : Byte_Buffer with Import, Address => Loan.Base;
         begin
            for I in 0 .. Natural'Min (Window_Bytes - 1, 8191) loop
               Win (I) := 0;
            end loop;
         end;
         ML.Close (Loan);
      end if;
   end Scrub_And_Close;

   procedure Start_Stream
     (Sess         : in out Stream_Session;
      Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Status       : out Exchange_Status;
      Detail       : out String;
      Detail_Len   : out Natural)
   is
      Mission    : constant String := "models.svc";
      Conv_Bytes : constant Natural := P.Block_Header_Bytes + User_Prompt'Length;
      Req_Bytes  : constant Natural :=
        P.Request_Header_Bytes + Model_Name'Length + Mission'Length
        + System_Text'Length + Conv_Bytes;
      Loan_Ok    : Boolean := False;
      Msg        : Message;
      Tag        : MessageTag;
      Eff_Dead   : constant Unsigned_64 :=
        CuBit.Messages.Deadline_After (Unsigned_64 (Deadline_Ms));
   begin
      Close_Stream (Sess);
      Status     := Err_Ipc_Failed;
      Detail     := [others => ' '];
      Detail_Len := 0;

      if Req_Bytes > Window_Bytes
        or else Model_Name'Length > P.Maximum_Model_Bytes
      then
         Status := Err_Request_Too_Large;
         Copy_Detail (Detail, Detail_Len, "request exceeds 64 KiB window");
         return;
      end if;

      ML.Create_Mapped (Window_Pages, Sess.Loan, Loan_Ok);
      if not Loan_Ok then
         Status := Err_No_Window;
         Copy_Detail (Detail, Detail_Len, "cannot allocate 64 KiB loan window");
         return;
      end if;

      declare
         Win      : Byte_Buffer with Import, Address => Sess.Loan.Base;
         Off      : Natural := P.Request_Header_Bytes;
         Has_Ceil : constant Boolean := (Cost_Ceiling /= Models.Unlimited_Cost);
      begin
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

         Put_LE (Win, Off + P.Block_Role_Offset, Unsigned_64 (P.Role'Enum_Rep (P.User)), 1);
         Put_LE (Win, Off + P.Block_Kind_Offset,
                 Unsigned_64 (P.Block_Kind'Enum_Rep (P.Text_Block)), 1);
         Put_LE (Win, Off + P.Block_Error_Offset, 0, 1);
         Put_LE (Win, Off + P.Block_A_Length_Offset, Unsigned_64 (User_Prompt'Length), 4);
         Put_LE (Win, Off + P.Block_B_Length_Offset, 0, 4);
         Put_LE (Win, Off + P.Block_C_Length_Offset, 0, 4);
         Put_Str (Win, Off + P.Block_Header_Bytes, User_Prompt);

         Msg := NULL_MESSAGE;
         Msg.tag := (label => P.Ask_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (Req_Bytes), Unsigned_64 (Window_Bytes)];
         Tag := ML.Call_Lending (Endpoint, Msg, Sess.Loan, Writable => True, Deadline => Eff_Dead);

         if Tag.label /= P.Reply_OK then
            if Tag.label = P.Reply_Error
              and then Msg.words (0) in 1 .. Unsigned_64 (P.Refusal'Enum_Rep (P.Refusal'Last))
            then
               Status := Err_Refused;
               for R in P.Refusal loop
                  if Unsigned_64 (P.Refusal'Enum_Rep (R)) = Msg.words (0) then
                     Copy_Detail (Detail, Detail_Len, P.Name (R));
                     exit;
                  end if;
               end loop;
            else
               Status := Err_Ipc_Failed;
               Copy_Detail (Detail, Detail_Len, "llm.svc Ask IPC failed");
            end if;
            Scrub_And_Close (Sess.Loan);
            return;
         end if;

         Sess.Active        := True;
         Sess.Endpoint      := Endpoint;
         Sess.Exchange      := Msg.words (0);
         Sess.Deadline_Ms   := Eff_Dead;
         Sess.Cost_Nano_Usd := 0;
         Sess.Output_Tokens := 0;
         Status             := Exchange_Ok;
      end;
   end Start_Stream;

   procedure Poll_Stream
     (Sess         : in out Stream_Session;
      Chunk        : out String;
      Chunk_Len    : out Natural;
      Done         : out Boolean;
      Final_Status : out Exchange_Status;
      Detail       : out String;
      Detail_Len   : out Natural)
   is
      Msg : Message;
      Tag : MessageTag;
   begin
      Chunk        := [others => ' '];
      Chunk_Len    := 0;
      Done         := False;
      Final_Status := Exchange_Ok;
      Detail       := [others => ' '];
      Detail_Len   := 0;

      if not Sess.Active or else not ML.Ready (Sess.Loan) then
         Done         := True;
         Final_Status := Err_Ipc_Failed;
         Copy_Detail (Detail, Detail_Len, "stream inactive");
         return;
      end if;

      Msg := NULL_MESSAGE;
      --  words(2) = 1 requests non-blocking pull from llm.svc so our worker
      --  can cooperatively check cancel/freeze/revoke flags every 10 ms.
      Msg.tag := (label => P.Pull_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Sess.Exchange, Unsigned_64 (Window_Bytes), 1, 0];
      Tag := HIPC.Call (Sess.Endpoint, Msg, Sess.Deadline_Ms);

      declare
         Win : Byte_Buffer with Import, Address => Sess.Loan.Base;
      begin
         if Tag.label = P.Reply_Text then
            declare
               Count : constant Natural :=
                 Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Window_Bytes)));
               N : Natural := 0;
            begin
               for I in 0 .. Count - 1 loop
                  exit when N >= Chunk'Length;
                  declare
                     C : constant Character := Character'Val (Win (I));
                  begin
                     N := N + 1;
                     Chunk (Chunk'First + N - 1) :=
                       (if C in ' ' .. '~' or else C = ASCII.LF then C else ' ');
                  end;
               end loop;
               Chunk_Len := N;
            end;

         elsif Tag.label = P.Reply_Content then
            null;

         elsif Tag.label = P.Reply_Done then
            declare
               Stop_Byte : constant Unsigned_8 := Win (P.Summary_Stop_Offset);
               Cost_U64  : constant Unsigned_64 := Get_LE (Win, P.Summary_Cost_Offset, 8);
               Out_U64   : constant Unsigned_64 := Get_LE (Win, P.Summary_Output_Offset, 8);
            begin
               Sess.Cost_Nano_Usd := Models.Nano_Usd (Cost_U64);
               Sess.Output_Tokens :=
                 (if Out_U64 > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Out_U64));
               if Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.End_Turn))
                 or else Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Max_Tokens))
                 or else Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Stop_Sequence))
               then
                  Final_Status := Exchange_Ok;
               elsif Stop_Byte = Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Cancelled)) then
                  Final_Status := Exchange_Cancelled;
                  Copy_Detail (Detail, Detail_Len, "cancelled");
               else
                  Final_Status := Err_Remote_Error;
                  Copy_Detail (Detail, Detail_Len, "stop=" & Unsigned_8'Image (Stop_Byte));
               end if;
            end;
            Done        := True;
            Sess.Active := False;
            Scrub_And_Close (Sess.Loan);

         else
            Final_Status := Err_Ipc_Failed;
            Copy_Detail (Detail, Detail_Len, "llm.svc Pull IPC failed");
            Done        := True;
            Sess.Active := False;
            Scrub_And_Close (Sess.Loan);
         end if;
      end;
   end Poll_Stream;

   procedure Cancel_Stream (Sess : in out Stream_Session) is
      Msg    : Message;
      Ignore : MessageTag;
      pragma Unreferenced (Ignore);
   begin
      if Sess.Active then
         Msg := NULL_MESSAGE;
         Msg.tag := (label => P.Cancel_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Sess.Exchange, 0, 0, 0];
         Ignore := HIPC.Call (Sess.Endpoint, Msg, CuBit.Messages.Deadline_After (200));
         Sess.Active := False;
      end if;
      Scrub_And_Close (Sess.Loan);
      Sess.Exchange := 0;
   end Cancel_Stream;

   procedure Close_Stream (Sess : in out Stream_Session) is
   begin
      Sess.Active   := False;
      Sess.Exchange := 0;
      Scrub_And_Close (Sess.Loan);
   end Close_Stream;

   procedure Ask_And_Stream
     (Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Result       : out Exchange_Result;
      Should_Abort : Abort_Predicate := null)
   is
      Sess   : Stream_Session;
      St     : Exchange_Status := Err_Ipc_Failed;
      Chunk  : String (1 .. 512);
      CLen   : Natural := 0;
      Done   : Boolean := False;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Result := (others => <>);

      Start_Stream
        (Sess         => Sess,
         Endpoint     => Endpoint,
         Model_Name   => Model_Name,
         System_Text  => System_Text,
         User_Prompt  => User_Prompt,
         Max_Tokens   => Max_Tokens,
         Cost_Ceiling => Cost_Ceiling,
         Deadline_Ms  => Deadline_Ms,
         Status       => St,
         Detail       => Result.Detail,
         Detail_Len   => Result.Detail_Len);
      if St /= Exchange_Ok then
         Result.Status := St;
         return;
      end if;

      loop
         if Should_Abort /= null and then Should_Abort.all then
            Cancel_Stream (Sess);
            Result.Status := Exchange_Cancelled;
            Copy_Detail (Result.Detail, Result.Detail_Len, "aborted");
            return;
         end if;

         Poll_Stream
           (Sess         => Sess,
            Chunk        => Chunk,
            Chunk_Len    => CLen,
            Done         => Done,
            Final_Status => St,
            Detail       => Result.Detail,
            Detail_Len   => Result.Detail_Len);

         if CLen > 0 then
            for I in 1 .. CLen loop
               exit when Result.Text_Len >= Result.Text'Last;
               declare
                  C : constant Character := Chunk (I);
               begin
                  Result.Text_Len := Result.Text_Len + 1;
                  Result.Text (Result.Text_Len) := (if C in ' ' .. '~' then C else ' ');
               end;
            end loop;
         end if;

         if Done then
            Result.Cost_Nano_Usd := Sess.Cost_Nano_Usd;
            Result.Output_Tokens := Sess.Output_Tokens;
            Result.Status        := St;
            Close_Stream (Sess);
            return;
         end if;

         if CLen = 0 then
            Ignore := CuBit.Waits.Sleep_For (10);
         end if;
      end loop;
   end Ask_And_Stream;

end Llm_Client;
