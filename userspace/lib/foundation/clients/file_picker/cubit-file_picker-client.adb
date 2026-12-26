------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.IPC;
with CuBit.Messages;

package body CuBit.File_Picker.Client is

   package IPC renames CuBit.Handles.IPC;
   package M   renames CuBit.Messages;
   use type M.Call_Ending;

   function Describe (Kind : Outcome_Kind) return String is
   begin
      case Kind is
         when Picked_Path         => return "selected file";
         when Picked_Folder       => return "selected folder";
         when Picked_Paths        => return "selected files";
         when Picked_Snapshot     => return "received file snapshot";
         when Cancelled           => return "file selection cancelled";
         when Denied              => return "file selection denied by trust-domain policy";
         when Busy                => return "file picker is already open";
         when Timed_Out           => return "file picker timed out";
         when Loan_Failed         => return "file picker transfer buffer unavailable";
         when Service_Unavailable => return "file picker service unavailable";
         when Call_Ended          => return "file picker closed unexpectedly";
         when Call_Revoked        => return "file picker capability revoked";
         when Malformed_Reply     => return "malformed file picker reply";
         when Protocol_Refused    => return "file picker refused request";
      end case;
   end Describe;

   procedure Pick
     (Target      : H.Endpoint;
      Flags       : FPP.Pick_Flags;
      Desc        : FPC.Pick_Descriptor;
      Loan        : CuBit.Memory_Loans.Buffer;
      Result      : out Pick_Result;
      Deadline_Ms : F.Milliseconds := Interactive_Deadline_Ms)
   is
      C        : constant F.Operation_Contract := CFP.Contract (CFP.Op_Pick_Open);
      Loan_Cap : Unsigned_64;
      Req_Len  : Natural := 0;
      Enc_OK   : Boolean := False;
      Msg      : M.Message := M.NULL_MESSAGE;
   begin
      Result := (others => <>);
      if not H.Valid (Target) then
         Result.Outcome := Service_Unavailable;
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan) then
         Result.Outcome := Loan_Failed;
         return;
      end if;
      Loan_Cap := CuBit.Memory_Loans.Byte_Length (Loan);
      if Loan_Cap < Unsigned_64 (C.Min_Loan_Bytes) then
         Result.Outcome := Loan_Failed;
         return;
      end if;

      declare
         Work_Len : constant Positive :=
           Positive (Unsigned_64'Min (Loan_Cap, Unsigned_64 (FPP.Interactive_Loan_Bytes)));
         Buf : FPC.Byte_Buffer (1 .. Work_Len)
           with Import, Address => Loan.Base;
      begin
         FPC.Encode_Request (Desc, Buf, Req_Len, Enc_OK);
         if not Enc_OK then
            Result.Outcome := Loan_Failed;
            return;
         end if;
      end;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 2,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words :=
        [0 => Unsigned_64 (Flags),
         1 => Unsigned_64 (Req_Len),
         2 => 0,
         3 => 0];

      declare
         C_Res : constant IPC.Call_Result :=
           IPC.Call_With
             (Target   => Target,
              Msg      => Msg,
              Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
              Handles  => [1 => CuBit.Memory_Loans.Lend (Loan, Writable => F.Loan_Writable (C.Loan))],
              Capacity => 1);
      begin
         CuBit.Memory_Loans.Revoke_Peers (Loan);

         if not C_Res.Answered then
            Result.Outcome := Service_Unavailable;
            return;
         end if;

         case M.Ending_Of (C_Res.Tag) is
            when M.Call_Timed_Out =>
               Result.Outcome := Timed_Out;
               return;
            when M.Call_Revoked =>
               Result.Outcome := Call_Revoked;
               return;
            when M.Call_Ended =>
               Result.Outcome := Call_Ended;
               return;
            when M.Call_Not_Delivered =>
               Result.Outcome := Service_Unavailable;
               return;
            when M.Call_Answered =>
               null;
         end case;

         if C_Res.Tag.label = FPP.Reply_Pick_Path then
            declare
               P_Len  : constant Unsigned_64 := Msg.words (0);
               R_Flgs : constant Unsigned_64 := Msg.words (1);
            begin
               if P_Len = 0 or else P_Len > FPP.Max_Path_Bytes or else P_Len > Loan_Cap then
                  Result.Outcome := Malformed_Reply;
                  return;
               end if;
               declare
                  Src : constant String (1 .. Natural (P_Len))
                    with Import, Address => Loan.Base;
               begin
                  Result.Path (1 .. Natural (P_Len)) := Src;
                  Result.Path_Len := Natural (P_Len);
               end;
               Result.Is_Writable := (R_Flgs and FPP.Result_Flag_RW) /= 0;
               Result.Outcome :=
                 (if (R_Flgs and FPP.Result_Flag_Folder) /= 0
                  then Picked_Folder
                  else Picked_Path);
            end;

         elsif C_Res.Tag.label = FPP.Reply_Pick_Paths then
            declare
               Used_B : constant Unsigned_64 := Msg.words (0);
               Count  : constant Unsigned_64 := Msg.words (1);
            begin
               if Used_B < 8
                 or else Used_B > Unsigned_64 (FPP.Interactive_Loan_Bytes)
                 or else Used_B > Loan_Cap
                 or else Count = 0
                 or else Count > Unsigned_64 (FPC.Max_Multi_Paths)
               then
                  Result.Outcome := Malformed_Reply;
                  return;
               end if;
               Result.Multi_Bytes := Natural (Used_B);
               Result.Multi_Count := Natural (Count);
               Result.Outcome     := Picked_Paths;
            end;

         elsif C_Res.Tag.label = FPP.Reply_Pick_Snapshot then
            declare
               Snap_Size : constant Unsigned_64 := Msg.words (0);
               Name_Len  : constant Unsigned_64 := Msg.words (1);
               Acc       : IPC.Accepted_Memory;
            begin
               if C_Res.Received.Count /= 1 then
                  Result.Outcome := Malformed_Reply;
                  return;
               end if;
               Acc := IPC.Accept_Memory (IPC.Carried_At (C_Res.Received, 1));
               if not Acc.OK then
                  declare
                     Ignore_Close : constant IPC.Close_Result :=
                       IPC.Close (IPC.Carried_At (C_Res.Received, 1));
                     pragma Unreferenced (Ignore_Close);
                  begin
                     null;
                  end;
                  Result.Outcome := Malformed_Reply;
                  return;
               end if;
               Result.Snapshot_Mem  := Acc.Value;
               Result.Snapshot_Size := Snap_Size;
               if Name_Len in 1 .. FPP.Max_Path_Bytes and then Name_Len <= Loan_Cap then
                  declare
                     Src : constant String (1 .. Natural (Name_Len))
                       with Import, Address => Loan.Base;
                  begin
                     Result.Path (1 .. Natural (Name_Len)) := Src;
                     Result.Path_Len := Natural (Name_Len);
                  end;
               end if;
               Result.Outcome := Picked_Snapshot;
            end;

         elsif C_Res.Tag.label = FPP.Reply_Pick_Cancelled then
            Result.Outcome := Cancelled;
         elsif C_Res.Tag.label = FPP.Reply_Pick_Denied then
            Result.Deny_Reason := Msg.words (0);
            Result.Outcome     := Denied;
         elsif C_Res.Tag.label = FPP.Reply_Pick_Busy then
            Result.Outcome := Busy;
         elsif C_Res.Tag.label = FPP.Reply_Pick_Error then
            Result.Outcome := Protocol_Refused;
         else
            Result.Outcome := Malformed_Reply;
         end if;

         --  Ensure any unexpected carried handle on non-snapshot replies is closed.
         if Result.Outcome /= Picked_Snapshot and then C_Res.Received.Count > 0 then
            for I in 1 .. C_Res.Received.Count loop
               declare
                  Ignore_C : constant IPC.Close_Result :=
                    IPC.Close_Word (C_Res.Received.Words (I));
                  pragma Unreferenced (Ignore_C);
               begin
                  null;
               end;
            end loop;
         end if;
      end;
   end Pick;

   procedure Cancel
     (Target      : H.Endpoint;
      Deadline_Ms : F.Milliseconds := Cancel_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CFP.Contract (CFP.Op_Pick_Cancel);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 0,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
   end Cancel;

end CuBit.File_Picker.Client;
