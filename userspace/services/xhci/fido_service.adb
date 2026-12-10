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
with CuBit.Memory_Loans;
with CuBit.String;
with Domain_Identities;
with USB_CCID_Protocol;
with XHCI;

package body FIDO_Service is
   package P renames USB_CCID_Protocol;
   package DI renames Domain_Identities;

   Deferred_Reply : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Pending        : Boolean := False;
   Pending_Is_In  : Boolean := False;
   Pending_Max    : Natural := 0;
   Loan_Mem       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
   Loan_Base      : System.Address := System.Null_Address;
   Loan_Bytes     : Unsigned_64 := 0;

   procedure Reply_Now
     (To : Process_ID; Label : Unsigned_32; Len : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
   begin
      Ignored := reply
        (To,
         (tag => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words => [W0, W1, W2, W3],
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
     (Label : Unsigned_32; Len : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
   begin
      Ignored := replyCap
        (Deferred_Reply,
         (tag => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words => [W0, W1, W2, W3],
          senderDomain => <>));
      Deferred_Reply := CuBit.Handles.No_Reply;
   end Reply_Deferred;

   function Busy return Boolean is (Pending);

   procedure Scrub_FIDO_DMA (Len : Natural) is
      N : constant Natural := Natural'Min (Len, P.FIDO_Report_Bytes);
      Ignored : System.Address;
      pragma Unreferenced (Ignored);
   begin
      if N > 0 and then System."/=" (XHCI.FIDO_Buffer, System.Null_Address) then
         Ignored := CuBit.String.memset
           (XHCI.FIDO_Buffer, 0, System.Storage_Elements.Storage_Count (N));
      end if;
   end Scrub_FIDO_DMA;

   procedure Complete (Progressed : out Boolean) is
      Done, OK : Boolean;
      Actual   : Natural;
      Copied   : System.Address;
      pragma Unreferenced (Copied);
   begin
      Progressed := False;
      if not Pending then
         return;
      end if;
      XHCI.Poll_FIDO (Done, OK, Actual, Progressed);
      if not Done then
         return;
      end if;
      if OK and then Pending_Is_In and then Actual > 0 and then Actual <= Pending_Max then
         Copied := CuBit.String.memcpy
           (Loan_Base, XHCI.FIDO_Buffer,
            System.Storage_Elements.Storage_Count (Actual));
      end if;
      Scrub_FIDO_DMA (Pending_Max);
      XHCI.Release_FIDO;
      Release_Loan;
      if OK then
         Reply_Deferred (P.Reply_OK, 1, Unsigned_64 (Actual));
      else
         Reply_Deferred (P.Reply_Error, 1, P.Err_Transfer);
      end if;
      Pending := False;
      Progressed := True;
   end Complete;

   procedure Serve (Sender : Process_ID; Request : Message) is
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      if Request.authorityTag /= P.CCID_Badge
        or else Request.senderDomain /= DI.System_Domain
      then
         Reply_Now (Sender, P.Reply_Error, 1, P.Err_Unauthorized);
         return;
      end if;

      case Request.tag.label is
         when P.Op_FIDO_Status =>
            Reply_Now
              (Sender, P.Reply_OK, 4,
               W0 => (if XHCI.Has_FIDO then 1 else 0),
               W1 => XHCI.FIDO_Generation,
               W2 => Unsigned_64 (XHCI.FIDO_Slot),
               W3 => Unsigned_64 (XHCI.FIDO_Packet_Bytes));

         when P.Op_FIDO_Out | P.Op_FIDO_In =>
            declare
               Is_In    : constant Boolean := Request.tag.label = P.Op_FIDO_In;
               Len_U64  : constant Unsigned_64 := Request.words (0);
               Len      : Natural;
               Acquired : Boolean := False;
               Accepted : Boolean := False;
            begin
               if not XHCI.Has_FIDO then
                  Reply_Now (Sender, P.Reply_Error, 1, P.Err_No_Device);
                  return;
               end if;
               if Pending or else XHCI.FIDO_Busy then
                  Reply_Now (Sender, P.Reply_Error, 1, P.Err_Busy);
                  return;
               end if;
               if Len_U64 = 0 or else Len_U64 > P.FIDO_Report_Bytes then
                  Reply_Now (Sender, P.Reply_Error, 1, P.Err_Bad_Length);
                  return;
               end if;
               Len := Natural (Len_U64);

               CuBit.Memory_Loans.Map_Offered
                 (Sender, Len_U64, Writable => Is_In,
                  Mem => Loan_Mem, Base => Loan_Base,
                  Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Now (Sender, P.Reply_Error, 1, P.Err_Bad_Loan);
                  return;
               end if;

               if not Is_In then
                  Copied := CuBit.String.memcpy
                    (XHCI.FIDO_Buffer, Loan_Base,
                     System.Storage_Elements.Storage_Count (Len));
               end if;

               declare
                  Saved : constant CuBit.Handles.IPC.Saved_Reply :=
                    CuBit.Handles.IPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     if not Is_In then
                        Scrub_FIDO_DMA (Len);
                     end if;
                     Release_Loan;
                     Reply_Now (Sender, P.Reply_Error, 1, P.Err_Busy);
                     return;
                  end if;
                  Deferred_Reply := Saved.Handle;
               end;

               if Is_In then
                  XHCI.Start_FIDO_In (Len, Accepted);
               else
                  XHCI.Start_FIDO_Out (Len, Accepted);
               end if;

               if not Accepted then
                  if not Is_In then
                     Scrub_FIDO_DMA (Len);
                  end if;
                  Release_Loan;
                  Reply_Deferred (P.Reply_Error, 1, P.Err_Transfer);
                  return;
               end if;

               Pending := True;
               Pending_Is_In := Is_In;
               Pending_Max := Len;
            end;

         when others =>
            Reply_Now (Sender, P.Reply_Error, 1, P.Err_Unauthorized);
      end case;
   end Serve;
end FIDO_Service;
