------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.String;
with Domain_Identities;
with USB_HID_Raw_Protocol;
with XHCI;

package body HID_Power_Service is
   package P     renames USB_HID_Raw_Protocol;
   package DI    renames Domain_Identities;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;

   Deferred_Reply : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Pending        : Boolean := False;
   Pending_Max    : Natural := 0;
   Loan_Mem       : MO.Memory := MO.No_Memory;
   Loan_Base      : System.Address := System.Null_Address;
   Loan_Bytes     : Unsigned_64 := 0;
   Wake_Target    : Notif.Waker := Notif.No_Waker;

   procedure Reply_Now
     (To    : Process_ID;
      Label : Unsigned_32;
      Len   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Ignored := reply
        (To,
         (tag          => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [W0, W1, W2, W3],
          senderDomain => <>));
   end Reply_Now;

   procedure Release_Loan is
   begin
      if Loan_Bytes > 0 then
         CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
         Loan_Base := System.Null_Address;
         Loan_Bytes := 0;
      end if;
   end Release_Loan;

   procedure Reply_Deferred
     (Label : Unsigned_32;
      Len   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Ignored := replyCap
        (Deferred_Reply,
         (tag          => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [W0, W1, W2, W3],
          senderDomain => <>));
      Deferred_Reply := CuBit.Handles.No_Reply;
   end Reply_Deferred;

   function Busy return Boolean is (Pending);

   procedure Complete (Progressed : out Boolean) is
      Intr_Arrived, Gen_Changed, Intr_Prog : Boolean := False;
      Ctrl_Done, Ctrl_OK, Ctrl_Prog : Boolean := False;
      Actual   : Natural := 0;
      Copied   : System.Address;
      Ignore_N : Unsigned_64;
      pragma Unreferenced (Copied, Ignore_N);
   begin
      Progressed := False;

      XHCI.Poll_HID_Power_Intr (Intr_Arrived, Gen_Changed, Intr_Prog);
      if Intr_Prog then
         Progressed := True;
      end if;
      if (Intr_Arrived or else Gen_Changed) and then Notif.Valid (Wake_Target) then
         Ignore_N := Notif.Wake (Wake_Target);
      end if;

      if not Pending then
         return;
      end if;

      XHCI.Poll_HID_Power_Ctrl (Ctrl_Done, Ctrl_OK, Actual, Ctrl_Prog);
      if Ctrl_Prog then
         Progressed := True;
      end if;
      if not Ctrl_Done then
         return;
      end if;

      if Ctrl_OK and then Actual > 0 and then Actual <= Pending_Max
        and then System."/=" (Loan_Base, System.Null_Address)
        and then System."/=" (XHCI.HID_Power_Ctrl_Buffer, System.Null_Address)
      then
         Copied := CuBit.String.memcpy
           (Loan_Base, XHCI.HID_Power_Ctrl_Buffer,
            System.Storage_Elements.Storage_Count (Actual));
      end if;

      XHCI.Release_HID_Power_Ctrl;
      Release_Loan;
      if Ctrl_OK then
         Reply_Deferred (P.Reply_OK, 2, Unsigned_64 (Actual), XHCI.HID_Power_Generation);
      else
         Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
      end if;
      Pending := False;
      Progressed := True;
   end Complete;

   procedure Serve (Sender : Process_ID; Request : Message) is
   begin
      if Request.authorityTag /= P.HID_Power_Badge
        or else Request.senderDomain /= DI.System_Domain
      then
         Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
         return;
      end if;

      case Request.tag.label is
         when P.Op_HID_Power_Status =>
            declare
               Flags : Unsigned_64 := 0;
            begin
               if XHCI.Has_HID_Power then
                  Flags := Flags or P.Flag_Present;
               end if;
               if XHCI.HID_Power_Has_Intr_In then
                  Flags := Flags or P.Flag_Has_Intr_In;
               end if;
               Reply_Now
                 (Sender, P.Reply_OK, 4,
                  W0 => Flags,
                  W1 => XHCI.HID_Power_Generation,
                  W2 => XHCI.HID_Power_Device_Info_Word,
                  W3 => Unsigned_64 (XHCI.HID_Power_Report_Desc_Bytes));
            end;

         when P.Op_HID_Power_Attach_Wake =>
            declare
               Offered  : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
               Acc_Wake : constant HIPC.Accepted_Waker :=
                 (if Offered.Count >= 1 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               Ignore_B : Boolean;
               Ignore_C : HIPC.Close_Result;
               pragma Unreferenced (Ignore_B, Ignore_C);
            begin
               if Acc_Wake.OK then
                  if Notif.Valid (Wake_Target) then
                     Ignore_B := Notif.Close (Wake_Target);
                  end if;
                  Wake_Target := Acc_Wake.Value;
                  Reply_Now (Sender, P.Reply_OK, 1, XHCI.HID_Power_Generation);
               else
                  for I in 1 .. Offered.Count loop
                     Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, I));
                  end loop;
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
               end if;
            end;

         when P.Op_HID_Power_Poll_Intr =>
            declare
               Len_U64    : constant Unsigned_64 := Request.words (0);
               Tmp_Mem    : MO.Memory := MO.No_Memory;
               Tmp_Base   : System.Address := System.Null_Address;
               Tmp_Bytes  : Unsigned_64 := 0;
               Acquired   : Boolean := False;
               Actual     : Natural := 0;
               Remaining  : Natural := 0;
               Dropped    : Unsigned_64 := 0;
            begin
               if Len_U64 = 0 or else Len_U64 > P.Max_Intr_Packet_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Length);
                  return;
               end if;
               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => True,
                  Mem => Tmp_Mem, Base => Tmp_Base,
                  Mapped_Bytes => Tmp_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;
               XHCI.Take_HID_Power_Intr
                 (Tmp_Base, Natural (Len_U64), Actual, Remaining, Dropped);
               CuBit.Memory_Loans.Close_Mapped (Tmp_Mem);
               Reply_Now
                 (Sender, P.Reply_OK, 4,
                  W0 => Unsigned_64 (Actual),
                  W1 => XHCI.HID_Power_Generation,
                  W2 => Unsigned_64 (Remaining),
                  W3 => Dropped);
            end;

         when P.Op_HID_Power_Get_Report_Desc =>
            declare
               Len_U64  : constant Unsigned_64 := Request.words (0);
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
            begin
               if not XHCI.Has_HID_Power then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Pending or else XHCI.HID_Power_Busy then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                  return;
               end if;
               if Len_U64 = 0 or else Len_U64 > P.Max_Report_Desc_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Length);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => True,
                  Mem => Loan_Mem, Base => Loan_Base,
                  Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Release_Loan;
                     Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                     return;
                  end if;
                  Deferred_Reply := Saved.Handle;
               end;

               XHCI.Start_HID_Power_Get_Report_Desc (Len, Accepted);
               if not Accepted then
                  Release_Loan;
                  Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
                  return;
               end if;

               Pending := True;
               Pending_Max := Len;
            end;

         when P.Op_HID_Power_Get_Report =>
            declare
               R_Type   : constant Unsigned_64 := Request.words (0);
               R_ID     : constant Unsigned_64 := Request.words (1);
               Len_U64  : constant Unsigned_64 := Request.words (2);
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
            begin
               if not XHCI.Has_HID_Power then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Pending or else XHCI.HID_Power_Busy then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                  return;
               end if;
               if R_Type not in P.Report_Type_Input | P.Report_Type_Feature
                 or else R_ID > 255
               then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Report);
                  return;
               end if;
               if Len_U64 = 0 or else Len_U64 > P.Max_Report_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Length);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => True,
                  Mem => Loan_Mem, Base => Loan_Base,
                  Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Release_Loan;
                     Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                     return;
                  end if;
                  Deferred_Reply := Saved.Handle;
               end;

               XHCI.Start_HID_Power_Get_Report
                 (Unsigned_8 (R_Type), Unsigned_8 (R_ID), Len, Accepted);
               if not Accepted then
                  Release_Loan;
                  Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
                  return;
               end if;

               Pending := True;
               Pending_Max := Len;
            end;

         when others =>
            Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
      end case;
   end Serve;
end HID_Power_Service;
