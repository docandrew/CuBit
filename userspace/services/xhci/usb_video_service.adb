------------------------------------------------------------------------------
--  CuBit System-Only USB Video Class (UVC 1.1 / 1.5) Service inside xhci.drv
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
with CuBit.USB_Video_Protocol;
with Domain_Identities;
with Memory_Object_ABI;
with UVC_Packet_Ring;
with XHCI;

package body USB_Video_Service is
   package P     renames CuBit.USB_Video_Protocol;
   package DI    renames Domain_Identities;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   use type Memory_Object_ABI.Outcome;

   Ring_Mem   : MO.Memory := MO.No_Memory;
   Ring_Addr  : System.Address := System.Null_Address;
   Video_Wake : Notif.Waker := Notif.No_Waker;

   Ctrl_Pending    : Boolean := False;
   Ctrl_Is_In      : Boolean := False;
   Ctrl_Max_Len    : Natural := 0;
   Ctrl_Reply      : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Ctrl_Loan_Mem   : MO.Memory := MO.No_Memory;
   Ctrl_Loan_Base  : System.Address := System.Null_Address;
   Ctrl_Loan_Bytes : Unsigned_64 := 0;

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

   procedure Reply_Deferred
     (Label : Unsigned_32;
      Len   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Ignored := replyCap
        (Ctrl_Reply,
         (tag          => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [W0, W1, W2, W3],
          senderDomain => <>));
      Ctrl_Reply := CuBit.Handles.No_Reply;
   end Reply_Deferred;

   procedure Release_Ctrl_Loan is
   begin
      if Ctrl_Loan_Bytes > 0 then
         CuBit.Memory_Loans.Close_Mapped (Ctrl_Loan_Mem);
         Ctrl_Loan_Base := System.Null_Address;
         Ctrl_Loan_Bytes := 0;
      end if;
   end Release_Ctrl_Loan;

   procedure Retire_Ring is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   begin
      if MO.Valid (Ring_Mem) then
         Ignore_MO := MO.Unmap (Ring_Mem);
         Ignore_MO := MO.Unadopt (Ring_Mem);
         Ignore_B := MO.Close (Ring_Mem);
         Ring_Mem := MO.No_Memory;
      end if;
      Ring_Addr := System.Null_Address;
      if Notif.Valid (Video_Wake) then
         Ignore_B := Notif.Close (Video_Wake);
         Video_Wake := Notif.No_Waker;
      end if;
   end Retire_Ring;

   function Busy return Boolean is (Ctrl_Pending);

   procedure Poll (Progressed : out Boolean) is
      Pkt_Pushed, Pkt_Prog : Boolean := False;
      Ctrl_Done, Ctrl_OK, Ctrl_Prog : Boolean := False;
      Actual   : Natural := 0;
      Copied   : System.Address;
      Ignore_N : Unsigned_64;
      pragma Unreferenced (Copied, Ignore_N);
   begin
      Progressed := False;

      XHCI.Poll_USB_Video (Pkt_Pushed, Pkt_Prog);
      if Pkt_Prog then
         Progressed := True;
      end if;
      if Pkt_Pushed and then Notif.Valid (Video_Wake) then
         Ignore_N := Notif.Wake (Video_Wake);
      end if;

      if not Ctrl_Pending then
         return;
      end if;

      XHCI.Poll_Video_Ctrl (Ctrl_Done, Ctrl_OK, Actual, Ctrl_Prog);
      if Ctrl_Prog then
         Progressed := True;
      end if;
      if not Ctrl_Done then
         return;
      end if;

      if Ctrl_OK and then Ctrl_Is_In and then Actual > 0 and then Actual <= Ctrl_Max_Len
        and then System."/=" (Ctrl_Loan_Base, System.Null_Address)
        and then System."/=" (XHCI.Video_Ctrl_Buffer, System.Null_Address)
      then
         Copied := CuBit.String.memcpy
           (Ctrl_Loan_Base, XHCI.Video_Ctrl_Buffer,
            System.Storage_Elements.Storage_Count (Actual));
      end if;

      XHCI.Release_Video_Ctrl;
      Release_Ctrl_Loan;
      if Ctrl_OK then
         Reply_Deferred (P.Reply_OK, 2, Unsigned_64 (Actual), XHCI.Video_Generation);
      else
         Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
      end if;
      Ctrl_Pending := False;
      Progressed := True;
   end Poll;

   procedure Serve (Sender : Process_ID; Request : Message) is
   begin
      if Request.authorityTag /= P.Video_Badge
        or else Request.senderDomain /= DI.System_Domain
      then
         Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
         return;
      end if;

      case Request.tag.label is
         when P.Op_USB_Video_Status =>
            declare
               Flags : Unsigned_64 := 0;
            begin
               if XHCI.Has_Video then
                  Flags := Flags or P.Flag_Present;
               end if;
               if XHCI.Video_Streaming then
                  Flags := Flags or P.Flag_Streaming;
               end if;
               if System."/=" (Ring_Addr, System.Null_Address) then
                  Flags := Flags or P.Flag_Ring_Attached;
               end if;
               Reply_Now
                 (Sender, P.Reply_OK, 4,
                  W0 => Flags,
                  W1 => XHCI.Video_Generation,
                  W2 => XHCI.Video_Device_Info_Word,
                  W3 => Unsigned_64 (XHCI.Video_Config_Desc_Bytes));
            end;

         when P.Op_USB_Video_Get_Config_Desc =>
            declare
               Len_U64   : constant Unsigned_64 := Request.words (0);
               Tmp_Mem   : MO.Memory := MO.No_Memory;
               Tmp_Base  : System.Address := System.Null_Address;
               Tmp_Bytes : Unsigned_64 := 0;
               Acquired  : Boolean := False;
               Actual    : Natural := 0;
            begin
               if not XHCI.Has_Video then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Len_U64 = 0 or else Len_U64 > P.Max_Config_Desc_Bytes then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Params);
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
               XHCI.Copy_Video_Config_Desc (Tmp_Base, Natural (Len_U64), Actual);
               CuBit.Memory_Loans.Close_Mapped (Tmp_Mem);
               Reply_Now (Sender, P.Reply_OK, 2, Unsigned_64 (Actual), XHCI.Video_Generation);
            end;

         when P.Op_USB_Video_Attach_Ring =>
            declare
               Offered   : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
               Acc_Mem   : constant HIPC.Accepted_Memory :=
                 (if Offered.Count >= 1 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               Acc_Wake  : constant HIPC.Accepted_Waker :=
                 (if Offered.Count >= 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
                  else (OK => False, Why => <>));
               Mapped    : System.Address := System.Null_Address;
               Ignore_MO : Memory_Object_ABI.Outcome;
               Ignore_B  : Boolean;
               Ignore_C  : HIPC.Close_Result;
               pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);

               procedure Cleanup_Offered (Keep_Mem : Boolean := False; Keep_Wake : Boolean := False) is
               begin
                  if not Keep_Mem then
                     if Acc_Mem.OK then
                        Ignore_B := MO.Close (Acc_Mem.Value);
                     elsif Offered.Count >= 1 then
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
                     end if;
                  end if;
                  if not Keep_Wake then
                     if Acc_Wake.OK then
                        Ignore_B := Notif.Close (Acc_Wake.Value);
                     elsif Offered.Count >= 2 then
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 2));
                     end if;
                  end if;
               end Cleanup_Offered;
            begin
               if not Acc_Mem.OK
                 or else MO.Page_Count_Of (Acc_Mem.Value) < Unsigned_64 (UVC_Packet_Ring.Ring_Pages)
               then
                  Cleanup_Offered;
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               if MO.Adopt (Acc_Mem.Value) /= Memory_Object_ABI.Done then
                  Cleanup_Offered;
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               if MO.Map (Acc_Mem.Value, Writable => True, Address => Mapped) /= Memory_Object_ABI.Done
                 or else System."=" (Mapped, System.Null_Address)
               then
                  Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                  Cleanup_Offered;
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               Retire_Ring;
               Ring_Mem := Acc_Mem.Value;
               Ring_Addr := Mapped;
               if Acc_Wake.OK then
                  Video_Wake := Acc_Wake.Value;
               else
                  Cleanup_Offered (Keep_Mem => True, Keep_Wake => False);
               end if;
               XHCI.Set_Video_Ring_Target (Ring_Addr);
               Reply_Now (Sender, P.Reply_OK, 1, XHCI.Video_Generation);
            end;

         when P.Op_USB_Video_Ctrl_Transfer =>
            declare
               Setup    : constant Unsigned_64 := Request.words (0);
               Len_U64  : constant Unsigned_64 := Request.words (1);
               Req_Type : constant Unsigned_8  := Unsigned_8 (Setup and 16#FF#);
               Req_Code : constant Unsigned_8  := Unsigned_8 (Shift_Right (Setup, 8) and 16#FF#);
               W_Value  : constant Unsigned_16 := Unsigned_16 (Shift_Right (Setup, 16) and 16#FFFF#);
               W_Index  : constant Unsigned_16 := Unsigned_16 (Shift_Right (Setup, 32) and 16#FFFF#);
               Is_In    : constant Boolean     := (Req_Type and 16#80#) /= 0;
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
               Copied   : System.Address;
               pragma Unreferenced (Copied);
            begin
               if not XHCI.Has_Video then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Ctrl_Pending or else XHCI.Video_Ctrl_Busy then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                  return;
               end if;
               if Req_Type not in 16#21# | 16#A1#
                 or else Len_U64 = 0 or else Len_U64 > P.Max_Control_Data_Bytes
               then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Params);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => Is_In,
                  Mem => Ctrl_Loan_Mem, Base => Ctrl_Loan_Base,
                  Mapped_Bytes => Ctrl_Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Loan);
                  return;
               end if;

               if not Is_In and then System."/=" (XHCI.Video_Ctrl_Buffer, System.Null_Address) then
                  Copied := CuBit.String.memcpy
                    (XHCI.Video_Ctrl_Buffer, Ctrl_Loan_Base,
                     System.Storage_Elements.Storage_Count (Len));
               end if;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Release_Ctrl_Loan;
                     Reply_Now (Sender, P.Reply_Err, 1, P.Err_Busy);
                     return;
                  end if;
                  Ctrl_Reply := Saved.Handle;
               end;

               XHCI.Start_Video_Ctrl_Transfer
                 (Req_Type, Req_Code, W_Value, W_Index, Len, Accepted);
               if not Accepted then
                  Release_Ctrl_Loan;
                  Reply_Deferred (P.Reply_Err, 1, P.Err_Transfer);
                  return;
               end if;

               Ctrl_Pending := True;
               Ctrl_Is_In := Is_In;
               Ctrl_Max_Len := Len;
            end;

         when P.Op_USB_Video_Start_Stream =>
            declare
               Alt_U64  : constant Unsigned_64 := Request.words (0);
               EP_U64   : constant Unsigned_64 := Request.words (1);
               Parm_U64 : constant Unsigned_64 := Request.words (2);
               Pkt      : constant Natural     := Natural (Parm_U64 and 16#FFFF#);
               Burst    : constant Natural     := Natural (Shift_Right (Parm_U64, 16) and 16#FF#);
               Interval : constant Unsigned_8  := Unsigned_8 (Shift_Right (Parm_U64, 24) and 16#FF#);
               OK       : Boolean := False;
            begin
               if not XHCI.Has_Video then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_No_Device);
                  return;
               end if;
               if Alt_U64 not in 1 .. 255 or else EP_U64 not in 16#81# .. 16#8F#
                 or else Pkt not in 1 .. 1024 or else Burst > 2
               then
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Bad_Params);
                  return;
               end if;
               XHCI.Start_Video_Stream
                 (Unsigned_8 (Alt_U64), Unsigned_8 (EP_U64), Pkt, Burst,
                  (if Interval = 0 then 1 else Interval), OK);
               if OK then
                  Reply_Now (Sender, P.Reply_OK, 1, XHCI.Video_Generation);
               else
                  Reply_Now (Sender, P.Reply_Err, 1, P.Err_Transfer);
               end if;
            end;

         when P.Op_USB_Video_Stop_Stream =>
            XHCI.Stop_Video_Stream;
            Reply_Now (Sender, P.Reply_OK, 1, XHCI.Video_Generation);

         when others =>
            Reply_Now (Sender, P.Reply_Err, 1, P.Err_Unauthorized);
      end case;
   end Serve;
end USB_Video_Service;
