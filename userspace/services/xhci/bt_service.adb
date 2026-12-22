------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Bluetooth_Types;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.String;
with CuBit.USB_BT_Protocol;
with Domain_Identities;
with XHCI;

package body BT_Service is
   package BT    renames CuBit.Bluetooth_Types;
   package P     renames CuBit.USB_BT_Protocol;
   package DI    renames Domain_Identities;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;

   type Pending_Kind is (Pending_None, Pending_Command, Pending_ACL_Out);

   Deferred_Reply : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Pending        : Pending_Kind := Pending_None;
   Pending_Len    : Natural := 0;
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

   procedure Scrub_Buffer (Addr : System.Address; Len : Natural; Limit : Natural) is
      N       : constant Natural := Natural'Min (Len, Limit);
      Ignored : System.Address;
      pragma Unreferenced (Ignored);
   begin
      if N > 0 and then System."/=" (Addr, System.Null_Address) then
         Ignored := CuBit.String.memset
           (Addr, 0, System.Storage_Elements.Storage_Count (N));
      end if;
   end Scrub_Buffer;

   function Busy return Boolean is (Pending /= Pending_None);

   procedure Complete (Progressed : out Boolean) is
      Evt_Arrived, ACL_Arrived, Gen_Changed, Rx_Prog : Boolean := False;
      Tx_Done, Tx_OK, Tx_Prog : Boolean := False;
      Actual   : Natural := 0;
      Ignore_N : Unsigned_64;
      pragma Unreferenced (Ignore_N);
   begin
      Progressed := False;

      XHCI.Poll_BT_Rx (Evt_Arrived, ACL_Arrived, Gen_Changed, Rx_Prog);
      if Rx_Prog then
         Progressed := True;
      end if;
      if (Evt_Arrived or else ACL_Arrived or else Gen_Changed)
        and then Notif.Valid (Wake_Target)
      then
         Ignore_N := Notif.Wake (Wake_Target);
      end if;

      if Pending = Pending_None then
         return;
      end if;

      if Pending = Pending_Command then
         XHCI.Poll_BT_Command (Tx_Done, Tx_OK, Actual, Tx_Prog);
         if Tx_Prog then
            Progressed := True;
         end if;
         if not Tx_Done then
            return;
         end if;
         Scrub_Buffer (XHCI.BT_Command_Buffer, Pending_Len, BT.Max_HCI_Command_Bytes);
         XHCI.Release_BT_Command;
      else
         XHCI.Poll_BT_ACL_Out (Tx_Done, Tx_OK, Actual, Tx_Prog);
         if Tx_Prog then
            Progressed := True;
         end if;
         if not Tx_Done then
            return;
         end if;
         Scrub_Buffer (XHCI.BT_ACL_Out_Buffer, Pending_Len, BT.Max_ACL_Packet_Bytes);
         XHCI.Release_BT_ACL_Out;
      end if;

      Release_Loan;
      if Tx_OK then
         Reply_Deferred (P.Reply_OK, 2, Unsigned_64 (Actual), XHCI.BT_Generation);
      else
         Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
      end if;
      Pending := Pending_None;
      Pending_Len := 0;
      Progressed := True;
   end Complete;

   procedure Serve (Sender : Process_ID; Request : Message) is
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      if Request.authorityTag /= P.BT_Badge
        or else Request.senderDomain /= DI.System_Domain
      then
         Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
         return;
      end if;

      case Request.tag.label is
         when P.Op_BT_Status =>
            declare
               Flags : Unsigned_64 := 0;
            begin
               if XHCI.Has_Bluetooth then
                  Flags := Flags or P.Flag_Present
                    or P.Flag_Has_Event_In
                    or P.Flag_Has_ACL_In
                    or P.Flag_Has_ACL_Out;
               end if;
               Reply_Now
                 (Sender, P.Reply_OK, 4,
                  W0 => Flags,
                  W1 => XHCI.BT_Generation,
                  W2 => XHCI.BT_Device_Info_Word,
                  W3 => XHCI.BT_Endpoint_Info_Word);
            end;

         when P.Op_BT_Attach_Wake =>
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
                  Reply_Now (Sender, P.Reply_OK, 1, XHCI.BT_Generation);
               else
                  for I in 1 .. Offered.Count loop
                     Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, I));
                  end loop;
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
               end if;
            end;

         when P.Op_BT_Send_Command =>
            declare
               Len_U64  : constant Unsigned_64 := Request.words (0);
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
            begin
               if not XHCI.Has_Bluetooth then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Pending /= Pending_None or else XHCI.BT_Busy then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                  return;
               end if;
               if Len_U64 < P.Min_HCI_Command_Bytes or else Len_U64 > BT.Max_HCI_Command_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Length);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => False,
                  Mem => Loan_Mem, Base => Loan_Base,
                  Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               Copied := CuBit.String.memcpy
                 (XHCI.BT_Command_Buffer, Loan_Base,
                  System.Storage_Elements.Storage_Count (Len));

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Scrub_Buffer (XHCI.BT_Command_Buffer, Len, BT.Max_HCI_Command_Bytes);
                     Release_Loan;
                     Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                     return;
                  end if;
                  Deferred_Reply := Saved.Handle;
               end;

               XHCI.Start_BT_Command (Len, Accepted);
               if not Accepted then
                  Scrub_Buffer (XHCI.BT_Command_Buffer, Len, BT.Max_HCI_Command_Bytes);
                  Release_Loan;
                  Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
                  return;
               end if;

               Pending := Pending_Command;
               Pending_Len := Len;
            end;

         when P.Op_BT_Send_ACL =>
            declare
               Len_U64  : constant Unsigned_64 := Request.words (0);
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
            begin
               if not XHCI.Has_Bluetooth then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Pending /= Pending_None or else XHCI.BT_Busy then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                  return;
               end if;
               if Len_U64 < P.Min_ACL_Packet_Bytes or else Len_U64 > BT.Max_ACL_Packet_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Length);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => False,
                  Mem => Loan_Mem, Base => Loan_Base,
                  Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               Copied := CuBit.String.memcpy
                 (XHCI.BT_ACL_Out_Buffer, Loan_Base,
                  System.Storage_Elements.Storage_Count (Len));

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Scrub_Buffer (XHCI.BT_ACL_Out_Buffer, Len, BT.Max_ACL_Packet_Bytes);
                     Release_Loan;
                     Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                     return;
                  end if;
                  Deferred_Reply := Saved.Handle;
               end;

               XHCI.Start_BT_ACL_Out (Len, Accepted);
               if not Accepted then
                  Scrub_Buffer (XHCI.BT_ACL_Out_Buffer, Len, BT.Max_ACL_Packet_Bytes);
                  Release_Loan;
                  Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
                  return;
               end if;

               Pending := Pending_ACL_Out;
               Pending_Len := Len;
            end;

         when P.Op_BT_Poll_Event | P.Op_BT_Poll_ACL =>
            declare
               Is_Event  : constant Boolean := Request.tag.label = P.Op_BT_Poll_Event;
               Max_Lim   : constant Unsigned_64 :=
                 (if Is_Event then BT.Max_HCI_Event_Bytes else BT.Max_ACL_Packet_Bytes);
               Len_U64   : constant Unsigned_64 := Request.words (0);
               Tmp_Mem   : MO.Memory := MO.No_Memory;
               Tmp_Base  : System.Address := System.Null_Address;
               Tmp_Bytes : Unsigned_64 := 0;
               Acquired  : Boolean := False;
               Actual    : Natural := 0;
               Remaining : Natural := 0;
               Dropped   : Unsigned_64 := 0;
            begin
               if Len_U64 = 0 or else Len_U64 > Max_Lim then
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
               if Is_Event then
                  XHCI.Take_BT_Event (Tmp_Base, Natural (Len_U64), Actual, Remaining, Dropped);
               else
                  XHCI.Take_BT_ACL_In (Tmp_Base, Natural (Len_U64), Actual, Remaining, Dropped);
               end if;
               CuBit.Memory_Loans.Close_Mapped (Tmp_Mem);
               Reply_Now
                 (Sender, P.Reply_OK, 4,
                  W0 => Unsigned_64 (Actual),
                  W1 => XHCI.BT_Generation,
                  W2 => Unsigned_64 (Remaining),
                  W3 => Dropped);
            end;

         when others =>
            Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
      end case;
   end Serve;
end BT_Service;
