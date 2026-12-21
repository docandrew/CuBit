------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Introductions;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Net_Manager_Control;
with CuBit.Startup_Tables;
with Desktop_Endpoints;
with Desktop_Status_Machines;

package body Desktop_Network_Refresh with SPARK_Mode => On is
   use Interfaces;
   use CuBit.Messages;
   package AW   renames Desktop_Async_Worker;
   package HIPC renames CuBit.Handles.IPC;
   package N    renames CuBit.Handles.Notifications;
   package SM   renames Desktop_Status_Machines;
   package WR   renames CuBit.Wifi_Report;
   package NMR  renames CuBit.Net_Manager_Report;
   package NMC  renames CuBit.Net_Manager_Control;
   package TF   renames CuBit.UI.Editor;
   use type N.ABI.Outcome;

   Reply_OK   : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_OK;
   Reply_Err  : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_Error;
   Page_Bytes : constant := 4_096;
   pragma Compile_Time_Error
     (C.Page_Bytes /= Page_Bytes or else NMC.Page_Bytes /= Page_Bytes, "one page each");

   type Wifi_Words is array (WR.Word_Index) of Unsigned_32 with Volatile_Components;

   subtype Request_Word_Count is Natural range 0 .. 4;

   function Request (Label : Unsigned_32; Length : Request_Word_Count;
                     W0, W1, W2, W3 : Unsigned_64 := 0)
     return Message is
     ((tag => (label => Label, length => Unsigned_8 (Length), protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>));

   Registered : Boolean := False;

   type Watch is record
      Notif    : N.Waitable := N.No_Waitable;
      Buf      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Armed    : Boolean := False;
      Shown    : Boolean := False;
      Seen     : Unsigned_32 := 0;
      Fresh    : Boolean := False;
      Retry_At : Unsigned_64 := 0;
      Pending  : Boolean := False;
   end record;
   Wifi_Watch, Net_Watch : Watch;
   Wifi_Value : WR.Report;
   Net_Value  : NMR.Report;

   type Pending_Wifi_Cmd is record
      Kind     : Wifi_Command := None;
      Name     : C.SSID;
      Pass_Buf : String (1 .. C.Passphrase_Length'Last) := [others => ASCII.NUL];
      Pass_Len : Natural range 0 .. C.Passphrase_Length'Last := 0;
   end record;
   Wifi_Cmd_Busy : Boolean := False;
   Wifi_Cmd_Req  : Pending_Wifi_Cmd;
   Wifi_Done     : Wifi_Result;

   type Pending_Net_Cmd is record
      Active      : Boolean := False;
      Name        : String (1 .. 16) := [others => ' '];
      Name_Len    : Natural range 0 .. 16 := 0;
      Source      : String (1 .. 1_024) := [others => ' '];
      Source_Len  : Natural range 0 .. 1_024 := 0;
      DNS_Changed : Boolean := False;
      DNS_1       : Unsigned_32 := 0;
      DNS_2       : Unsigned_32 := 0;
   end record;
   Net_Cmd_Busy : Boolean := False;
   Net_Cmd_Req  : Pending_Net_Cmd;
   Net_Done     : Net_Result;

   function Initial_Wifi_Endpoint return CuBit.Handles.Endpoint;
   function Initial_Wifi_Endpoint return CuBit.Handles.Endpoint
   with SPARK_Mode => Off
   is
   begin
      return Desktop_Endpoints.Wifi_Service;
   end Initial_Wifi_Endpoint;

   function Net_Endpoint return CuBit.Handles.Endpoint;
   function Net_Endpoint return CuBit.Handles.Endpoint
   with SPARK_Mode => Off
   is
   begin
      return Desktop_Endpoints.Net_Manager;
   end Net_Endpoint;

   Wifi_Handle       : CuBit.Handles.Endpoint := Initial_Wifi_Endpoint;
   Wifi_Handle_Owned : Boolean := False;

   --  Locked accessors: GNATprove enforces AW.Lock_Held at every call site.
   function Wifi_Endpoint_Locked return CuBit.Handles.Endpoint is (Wifi_Handle)
   with Pre => AW.Lock_Held;
   function Wifi_Granted_Locked return Boolean is (CuBit.Handles.Valid (Wifi_Handle))
   with Pre => AW.Lock_Held;

   --  Unlocked accessors: GNATprove forbids calling these while AW.Lock_Held.
   procedure Get_Wifi_Endpoint (EP : out CuBit.Handles.Endpoint)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Get_Wifi_Endpoint (EP : out CuBit.Handles.Endpoint) is
   begin
      AW.Lock;
      EP := Wifi_Handle;
      AW.Unlock;
   end Get_Wifi_Endpoint;

   function Wifi_Granted return Boolean
   with SPARK_Mode => Off
   is
      EP : CuBit.Handles.Endpoint;
   begin
      Get_Wifi_Endpoint (EP);
      return CuBit.Handles.Valid (EP);
   end Wifi_Granted;

   function Net_Granted_Locked return Boolean is (CuBit.Handles.Valid (Net_Endpoint))
   with Pre => AW.Lock_Held;

   function Net_Granted return Boolean is (CuBit.Handles.Valid (Net_Endpoint));

   procedure Refresh_Wifi_Handle_IPC
     (Refreshed : out Boolean;
      New_Ep    : out CuBit.Handles.Endpoint)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Refresh_Wifi_Handle_IPC
     (Refreshed : out Boolean;
      New_Ep    : out CuBit.Handles.Endpoint)
   with SPARK_Mode => Off
   is
      Ref : constant CuBit.Introductions.Result :=
        CuBit.Introductions.Refresh_Wifi (Timeout_Ms => 500);
      use type CuBit.Introductions.Outcome;
   begin
      Refreshed := False;
      New_Ep := CuBit.Handles.No_Endpoint;
      if Ref.Kind = CuBit.Introductions.Introduced then
         Refreshed := True;
         New_Ep := Ref.Value;
      end if;
   end Refresh_Wifi_Handle_IPC;

   procedure Close_Endpoint_IPC (EP : CuBit.Handles.Endpoint)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Close_Endpoint_IPC (EP : CuBit.Handles.Endpoint)
   with SPARK_Mode => Off
   is
      Ignore_Cl : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Cl);
   begin
      Ignore_Cl := HIPC.Close (EP);
   end Close_Endpoint_IPC;

   procedure Try_Refresh_Wifi_Endpoint (Refreshed : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Try_Refresh_Wifi_Endpoint (Refreshed : out Boolean) is
      New_Ep     : CuBit.Handles.Endpoint;
      Old_Handle : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Close_Old  : Boolean := False;
   begin
      Refresh_Wifi_Handle_IPC (Refreshed, New_Ep);
      if not Refreshed then
         return;
      end if;
      AW.Lock;
      if Wifi_Handle_Owned and then CuBit.Handles.Valid (Wifi_Handle) then
         Old_Handle := Wifi_Handle;
         Close_Old := True;
      end if;
      Wifi_Handle := New_Ep;
      Wifi_Handle_Owned := True;
      Wifi_Watch.Seen := 0;
      Wifi_Watch.Armed := False;
      Wifi_Watch.Retry_At := 0;
      AW.Unlock;
      if Close_Old then
         Close_Endpoint_IPC (Old_Handle);
      end if;
   end Try_Refresh_Wifi_Endpoint;

   function Has_Ready return Boolean
   with SPARK_Mode => Off
   is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Wifi_Watch.Fresh
        or else Net_Watch.Fresh
        or else Wifi_Done.Done /= None
        or else Net_Done.Fresh;
      AW.Unlock;
      return Result;
   end Has_Ready;

   procedure Read_Wifi_Loan
     (Buf      : CuBit.Memory_Loans.Buffer;
      Item_Out : out WR.Report;
      New_Seen : out Unsigned_32;
      Valid    : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Read_Wifi_Loan
     (Buf      : CuBit.Memory_Loans.Buffer;
      Item_Out : out WR.Report;
      New_Seen : out Unsigned_32;
      Valid    : out Boolean)
   with SPARK_Mode => Off
   is
      Words : Wifi_Words with Import, Address => Buf.Base;
      Copy  : WR.Words;
   begin
      for I in Copy'Range loop
         Copy (I) := Words (I);
      end loop;
      declare
         D : constant WR.Decoded_Report := WR.Decode (Copy);
      begin
         if D.Valid then
            Item_Out := D.Item;
            New_Seen := D.Item.Generation;
         else
            Item_Out := (others => <>);
            New_Seen := 0;
         end if;
         Valid := D.Valid;
      end;
   end Read_Wifi_Loan;

   procedure Read_Net_Loan
     (Buf      : CuBit.Memory_Loans.Buffer;
      Item_Out : out NMR.Report;
      New_Seen : out Unsigned_32;
      Valid    : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Read_Net_Loan
     (Buf      : CuBit.Memory_Loans.Buffer;
      Item_Out : out NMR.Report;
      New_Seen : out Unsigned_32;
      Valid    : out Boolean)
   with SPARK_Mode => Off
   is
      Words : NMR.Words with Import, Volatile, Address => Buf.Base;
      Copy  : constant NMR.Words := Words;
      D     : constant NMR.Decoded_Report := NMR.Decode (Copy);
   begin
      if D.Valid then
         Item_Out := D.Item;
         New_Seen := D.Item.Generation;
      else
         Item_Out := (others => <>);
         New_Seen := 0;
      end if;
      Valid := D.Valid;
   end Read_Net_Loan;

   type Watch_IPC_Outcome is (Loan_Failed, Waker_Failed, Call_Failed, Reply_Err_Status, Unchanged, Updated);

   procedure Call_Watch_IPC
     (Service    : CuBit.Handles.Endpoint;
      Label      : Unsigned_32;
      Notif      : N.Waitable;
      Buf        : in out CuBit.Memory_Loans.Buffer;
      Local_Seen : in out Unsigned_32;
      Outcome    : out Watch_IPC_Outcome;
      Now_Ms     : out Unsigned_64)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Call_Watch_IPC
     (Service    : CuBit.Handles.Endpoint;
      Label      : Unsigned_32;
      Notif      : N.Waitable;
      Buf        : in out CuBit.Memory_Loans.Buffer;
      Local_Seen : in out Unsigned_32;
      Outcome    : out Watch_IPC_Outcome;
      Now_Ms     : out Unsigned_64)
   with SPARK_Mode => Off
   is
      Waker        : N.Waker := N.No_Waker;
      Msg          : Message;
      Res          : HIPC.Call_Result;
      Created      : Boolean;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      Outcome := Call_Failed;
      begin
         if not CuBit.Memory_Loans.Ready (Buf) then
            CuBit.Memory_Loans.Create_Mapped (1, Buf, Created);
            if not Created then
               Now_Ms := CuBit.Monotonic.Milliseconds;
               Outcome := Loan_Failed;
               return;
            end if;
            Local_Seen := 0;
         end if;
         if not N.Valid (Notif)
           or else N.Mint_Waker (Notif, 1, Grant => False, Result => Waker) /= N.ABI.Ok
         then
            Now_Ms := CuBit.Monotonic.Milliseconds;
            Outcome := Waker_Failed;
            return;
         end if;
         Msg := Request (Label, 2, 0, Unsigned_64 (Local_Seen));
         Res := HIPC.Call_With
           (Service, Msg, Deadline_After (1_000),
            [1 => HIPC.Moved (Waker), 2 => CuBit.Memory_Loans.Lend (Buf, Writable => True)], 0);
         if not Res.Sent_Taken then
            Ignore_Close := N.Close (Waker);
         end if;
         Now_Ms := CuBit.Monotonic.Milliseconds;
         if not Res.Answered then
            Outcome := Call_Failed;
         elsif Res.Tag.label /= Reply_OK then
            Outcome := Reply_Err_Status;
         elsif Msg.words (0) /= Unsigned_64 (Local_Seen) then
            Outcome := Updated;
         else
            Outcome := Unchanged;
         end if;
      exception
         when E : others =>
            Now_Ms := CuBit.Monotonic.Milliseconds;
            Outcome := Call_Failed;
            begin
               debugPrint
                 ("desktop: network watch step exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
   end Call_Watch_IPC;

   procedure Run_Poll_Watch
     (Is_Wifi     : Boolean;
      Service     : CuBit.Handles.Endpoint;
      Label       : Unsigned_32;
      Notif       : N.Waitable;
      Buf_In      : CuBit.Memory_Loans.Buffer;
      Seen_In     : Unsigned_32;
      Notify_Main : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Run_Poll_Watch
     (Is_Wifi     : Boolean;
      Service     : CuBit.Handles.Endpoint;
      Label       : Unsigned_32;
      Notif       : N.Waitable;
      Buf_In      : CuBit.Memory_Loans.Buffer;
      Seen_In     : Unsigned_32;
      Notify_Main : out Boolean)
   is
      Buf        : CuBit.Memory_Loans.Buffer := Buf_In;
      Local_Seen : Unsigned_32 := Seen_In;
      Outcome    : Watch_IPC_Outcome;
      Now_Ms     : Unsigned_64;
   begin
      Notify_Main := False;
      if not CuBit.Handles.Valid (Service) then
         return;
      end if;

      Call_Watch_IPC (Service, Label, Notif, Buf, Local_Seen, Outcome, Now_Ms);

      case Outcome is
         when Loan_Failed =>
            AW.Lock;
            if Is_Wifi then
               Wifi_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
            else
               Net_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
            end if;
            AW.Unlock;

         when Waker_Failed =>
            AW.Lock;
            if Is_Wifi then
               Wifi_Watch.Buf := Buf;
               Wifi_Watch.Seen := Local_Seen;
               Wifi_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
            else
               Net_Watch.Buf := Buf;
               Net_Watch.Seen := Local_Seen;
               Net_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
            end if;
            AW.Unlock;

         when Call_Failed | Reply_Err_Status =>
            declare
               Refreshed : Boolean := False;
            begin
               if Is_Wifi and then Outcome = Call_Failed then
                  Try_Refresh_Wifi_Endpoint (Refreshed);
               end if;
               AW.Lock;
               if Is_Wifi then
                  Wifi_Watch.Buf := Buf;
                  if Refreshed then
                     Wifi_Watch.Seen := 0;
                     Wifi_Watch.Retry_At := Now_Ms + 50;
                  else
                     Wifi_Watch.Seen := Local_Seen;
                     if Wifi_Watch.Shown then
                        Wifi_Watch.Shown := False;
                        Wifi_Watch.Fresh := True;
                        Notify_Main := True;
                     end if;
                     Wifi_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
                  end if;
               else
                  Net_Watch.Buf := Buf;
                  Net_Watch.Seen := Local_Seen;
                  if Net_Watch.Shown then
                     Net_Watch.Shown := False;
                     Net_Watch.Fresh := True;
                     Notify_Main := True;
                  end if;
                  Net_Watch.Retry_At := Now_Ms + SM.Retry_Ms;
               end if;
               AW.Set_Ready_Locked (AW.Job_Network_Watch, Wifi_Watch.Fresh or else Net_Watch.Fresh);
               AW.Unlock;
            end;

         when Updated =>
            if Is_Wifi then
               declare
                  New_Val  : WR.Report;
                  New_Seen : Unsigned_32;
                  Valid    : Boolean;
               begin
                  Read_Wifi_Loan (Buf, New_Val, New_Seen, Valid);
                  AW.Lock;
                  Wifi_Watch.Buf := Buf;
                  Wifi_Watch.Armed := True;
                  Wifi_Watch.Retry_At := 0;
                  if Valid then
                     Wifi_Value := New_Val;
                     Wifi_Watch.Seen := New_Seen;
                     Wifi_Watch.Shown := True;
                     Wifi_Watch.Fresh := True;
                     Notify_Main := True;
                  end if;
                  AW.Set_Ready_Locked (AW.Job_Network_Watch, Wifi_Watch.Fresh or else Net_Watch.Fresh);
                  AW.Unlock;
               end;
            else
               declare
                  New_Val  : NMR.Report;
                  New_Seen : Unsigned_32;
                  Valid    : Boolean;
               begin
                  Read_Net_Loan (Buf, New_Val, New_Seen, Valid);
                  AW.Lock;
                  Net_Watch.Buf := Buf;
                  Net_Watch.Armed := True;
                  Net_Watch.Retry_At := 0;
                  if Valid then
                     Net_Value := New_Val;
                     Net_Watch.Seen := New_Seen;
                     Net_Watch.Shown := True;
                     Net_Watch.Fresh := True;
                     Notify_Main := True;
                  end if;
                  AW.Set_Ready_Locked (AW.Job_Network_Watch, Wifi_Watch.Fresh or else Net_Watch.Fresh);
                  AW.Unlock;
               end;
            end if;

         when Unchanged =>
            AW.Lock;
            if Is_Wifi then
               Wifi_Watch.Buf := Buf;
               Wifi_Watch.Seen := Local_Seen;
               Wifi_Watch.Armed := True;
               Wifi_Watch.Retry_At := 0;
            else
               Net_Watch.Buf := Buf;
               Net_Watch.Seen := Local_Seen;
               Net_Watch.Armed := True;
               Net_Watch.Retry_At := 0;
            end if;
            AW.Unlock;
      end case;
   end Run_Poll_Watch;

   procedure Step_Network_Watch (More_Work : out Boolean; Notify_Main : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Step_Network_Watch (More_Work : out Boolean; Notify_Main : out Boolean) is
      Do_Wifi : Boolean := False;
      Do_Net  : Boolean := False;
      W_Notif : N.Waitable := N.No_Waitable;
      W_Buf   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      W_Seen  : Unsigned_32 := 0;
      EP      : CuBit.Handles.Endpoint;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Wifi_Watch.Pending then
         Do_Wifi := True;
         Wifi_Watch.Pending := False;
         W_Notif := Wifi_Watch.Notif;
         W_Buf := Wifi_Watch.Buf;
         W_Seen := Wifi_Watch.Seen;
         More_Work := Net_Watch.Pending;
      elsif Net_Watch.Pending then
         Do_Net := True;
         Net_Watch.Pending := False;
         W_Notif := Net_Watch.Notif;
         W_Buf := Net_Watch.Buf;
         W_Seen := Net_Watch.Seen;
      end if;
      AW.Unlock;

      if Do_Wifi then
         Get_Wifi_Endpoint (EP);
         Run_Poll_Watch (True, EP, C.Label (C.Watch), W_Notif, W_Buf, W_Seen, Notify_Main);
      elsif Do_Net then
         Run_Poll_Watch (False, Net_Endpoint, NMC.Label (NMC.Watch), W_Notif, W_Buf, W_Seen, Notify_Main);
      end if;
   end Step_Network_Watch;

   procedure Execute_Wifi_Cmd_IPC
     (Cmd     : in out Pending_Wifi_Cmd;
      Service : CuBit.Handles.Endpoint;
      Res_Val : out Wifi_Result)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Execute_Wifi_Cmd_IPC
     (Cmd     : in out Pending_Wifi_Cmd;
      Service : CuBit.Handles.Endpoint;
      Res_Val : out Wifi_Result)
   with SPARK_Mode => Off
   is
      Msg           : Message;
      Tag           : MessageTag;
      Delivered, OK : Boolean;
      Valid_EP      : constant Boolean := CuBit.Handles.Valid (Service);
   begin
      Res_Val := (Done => Cmd.Kind, Delivered => False, OK => False, Why_Not => C.Malformed);
      begin
         case Cmd.Kind is
            when None =>
               null;
            when Store_Passphrase =>
               declare
                  Len  : constant Natural := Cmd.Pass_Len;
                  Buf  : CuBit.Memory_Loans.Buffer;
                  Lent : Boolean := False;
               begin
                  if Valid_EP and then Len in C.Passphrase_Length and then C.Normal (Cmd.Name) then
                     CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
                     if Lent then
                        declare
                           Text : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
                        begin
                           for I in 1 .. Cmd.Name.Length loop
                              Text (I) := Character'Val (Cmd.Name.Octets (I));
                           end loop;
                           Text (Cmd.Name.Length + 1 .. Cmd.Name.Length + Len) :=
                             Cmd.Pass_Buf (1 .. Len);
                           Cmd.Pass_Buf := [others => ASCII.NUL];
                           Cmd.Pass_Len := 0;
                           Msg := Request (C.Label (C.Set_Passphrase), 3, 0, 0,
                                           C.Lengths_Word (Cmd.Name.Length, Len));
                           Tag := CuBit.Memory_Loans.Call_Lending
                             (Service, Msg, Buf, Writable => False,
                              Deadline => Deadline_After (2_000));
                           Text := [others => ASCII.NUL];
                           pragma Inspection_Point (Text);
                        end;
                        CuBit.Memory_Loans.Close (Buf);
                        Delivered := Tag /= NULL_TAG;
                        OK := Delivered and then Tag.label = Reply_OK;
                        Res_Val :=
                          (Done => Store_Passphrase, Delivered => Delivered, OK => OK,
                           Why_Not => (if Delivered and then Tag.label = Reply_Err
                                         and then Msg.words (0) in 1 .. 7
                                       then C.Refusal'Enum_Val (Msg.words (0))
                                       else C.Malformed));
                     end if;
                  end if;
                  Cmd.Pass_Buf := [others => ASCII.NUL];
                  Cmd.Pass_Len := 0;
               end;
            when Join | Forget =>
               if Valid_EP and then C.Normal (Cmd.Name) then
                  declare
                     W   : constant C.Words4 := C.Encode (Cmd.Name);
                     Lbl : constant Unsigned_32 :=
                       (if Cmd.Kind = Join then C.Label (C.Join) else C.Label (C.Forget));
                  begin
                     Msg := Request (Lbl, C.SSID_Words, W (0), W (1), W (2), W (3));
                     Tag := capCall (Service, Msg, Deadline_After (2_000));
                     Delivered := Tag /= NULL_TAG;
                     OK := Delivered and then Tag.label = Reply_OK;
                     Res_Val :=
                       (Done => Cmd.Kind, Delivered => Delivered, OK => OK,
                        Why_Not => (if Delivered and then Tag.label = Reply_Err
                                      and then Msg.words (0) in 1 .. 7
                                    then C.Refusal'Enum_Val (Msg.words (0))
                                    else C.Malformed));
                  end;
               end if;
            when Refresh =>
               if Valid_EP then
                  Msg := Request (C.Label (C.Refresh), 0);
                  Tag := capCall (Service, Msg, Deadline_After (2_000));
                  Delivered := Tag /= NULL_TAG;
                  OK := Delivered and then Tag.label = Reply_OK;
                  Res_Val :=
                    (Done => Refresh, Delivered => Delivered, OK => OK,
                     Why_Not => (if Delivered and then Tag.label = Reply_Err
                                   and then Msg.words (0) in 1 .. 7
                                 then C.Refusal'Enum_Val (Msg.words (0))
                                 else C.Malformed));
               end if;
         end case;
      exception
         when E : others =>
            Cmd.Pass_Buf := [others => ASCII.NUL];
            begin
               debugPrint
                 ("desktop: wifi cmd step exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
   end Execute_Wifi_Cmd_IPC;

   procedure Step_Wifi_Cmd (More_Work : out Boolean; Notify_Main : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Step_Wifi_Cmd (More_Work : out Boolean; Notify_Main : out Boolean) is
      Cmd       : Pending_Wifi_Cmd;
      Service   : CuBit.Handles.Endpoint;
      Res_Val   : Wifi_Result;
      Refreshed : Boolean;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Wifi_Cmd_Req.Kind = None then
         AW.Unlock;
         return;
      end if;
      Cmd := Wifi_Cmd_Req;
      Wifi_Cmd_Req.Pass_Buf := [others => ASCII.NUL];
      Wifi_Cmd_Req.Kind := None;
      Wifi_Cmd_Req.Pass_Len := 0;
      Service := Wifi_Endpoint_Locked;
      AW.Unlock;

      Execute_Wifi_Cmd_IPC (Cmd, Service, Res_Val);

      if Cmd.Kind /= None and then not Res_Val.Delivered then
         Try_Refresh_Wifi_Endpoint (Refreshed);
         pragma Unreferenced (Refreshed);
      end if;

      AW.Lock;
      Wifi_Done := Res_Val;
      Wifi_Cmd_Busy := False;
      AW.Set_Ready_Locked (AW.Job_Net_Wifi_Cmd, Wifi_Done.Done /= None);
      AW.Unlock;
      Notify_Main := True;
   end Step_Wifi_Cmd;

   procedure Execute_Net_Apply_IPC
     (Cmd       : Pending_Net_Cmd;
      Delivered : out Boolean;
      OK        : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held,
        Always_Terminates;

   procedure Execute_Net_Apply_IPC
     (Cmd       : Pending_Net_Cmd;
      Delivered : out Boolean;
      OK        : out Boolean)
   with SPARK_Mode => Off
   is
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : Message;
      Tag  : MessageTag;
   begin
      Delivered := False;
      OK := False;
      begin
         if Net_Granted and then Cmd.Name_Len in 1 .. 16 and then Cmd.Source_Len in 1 .. 1_024 then
            CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
            if Lent then
               declare
                  Text : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
               begin
                  Text (1 .. Cmd.Name_Len) := Cmd.Name (1 .. Cmd.Name_Len);
                  Text (Cmd.Name_Len + 1 .. Cmd.Name_Len + Cmd.Source_Len) :=
                    Cmd.Source (1 .. Cmd.Source_Len);
                  Msg := Request (NMC.Label (NMC.Apply), 2, 0,
                                  NMC.Lengths_Word (Cmd.Name_Len, Cmd.Source_Len));
                  Tag := CuBit.Memory_Loans.Call_Lending
                    (Net_Endpoint, Msg, Buf, Writable => False, Deadline => Deadline_After (2_000));
                  Text := [others => ASCII.NUL];
                  pragma Inspection_Point (Text);
               end;
               CuBit.Memory_Loans.Close (Buf);
               Delivered := Tag /= NULL_TAG;
               OK := Delivered and then Tag.label = Reply_OK;
               if OK and then Cmd.DNS_Changed then
                  Msg := Request (NMC.Label (NMC.Set_DNS), 3, Unsigned_64 (Cmd.DNS_1),
                                  Unsigned_64 (Cmd.DNS_2),
                                  Unsigned_64 (NMC.DNS_Choice'Enum_Rep
                                    (if Cmd.DNS_1 = 0 then NMC.Use_Settings else NMC.Use_These)));
                  Tag := capCall (Net_Endpoint, Msg, Deadline_After (2_000));
                  Delivered := Tag /= NULL_TAG;
                  OK := Delivered and then Tag.label = Reply_OK;
               end if;
            end if;
         end if;
      exception
         when E : others =>
            Delivered := False;
            OK := False;
            begin
               debugPrint
                 ("desktop: net apply step exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
   end Execute_Net_Apply_IPC;

   procedure Step_Net_Apply_Cmd (More_Work : out Boolean; Notify_Main : out Boolean)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Step_Net_Apply_Cmd (More_Work : out Boolean; Notify_Main : out Boolean) is
      Cmd           : Pending_Net_Cmd;
      Delivered, OK : Boolean;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if not Net_Cmd_Req.Active then
         AW.Unlock;
         return;
      end if;
      Cmd := Net_Cmd_Req;
      Net_Cmd_Req.Active := False;
      AW.Unlock;

      Execute_Net_Apply_IPC (Cmd, Delivered, OK);

      AW.Lock;
      Net_Done := (Fresh => True, Delivered => Delivered, OK => OK);
      Net_Cmd_Busy := False;
      AW.Set_Ready_Locked (AW.Job_Net_Apply_Cmd, True);
      AW.Unlock;
      Notify_Main := True;
   end Step_Net_Apply_Cmd;

   procedure Init_Network_Workers_Locked
   with Pre  => AW.Lock_Held,
        Post => AW.Lock_Held,
        Always_Terminates;

   procedure Init_Network_Workers_Locked
   with SPARK_Mode => Off
   is
      Self_Proc    : CuBit.Handles.Process;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      Self_Proc := CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text);
      if CuBit.Handles.Valid (Self_Proc) then
         if Wifi_Granted_Locked and then not N.Valid (Wifi_Watch.Notif) then
            if N.Create (Self_Proc, Wifi_Watch.Notif) = N.ABI.Ok then
               if N.Bind_Leaf_To_Thread (Wifi_Watch.Notif, 16#20#) /= N.ABI.Ok then
                  Ignore_Close := N.Close (Wifi_Watch.Notif);
                  Wifi_Watch.Notif := N.No_Waitable;
               end if;
            end if;
         end if;

         if Net_Granted_Locked and then not N.Valid (Net_Watch.Notif) then
            if N.Create (Self_Proc, Net_Watch.Notif) = N.ABI.Ok then
               if N.Bind_Leaf_To_Thread (Net_Watch.Notif, 16#40#) /= N.ABI.Ok then
                  Ignore_Close := N.Close (Net_Watch.Notif);
                  Net_Watch.Notif := N.No_Waitable;
               end if;
            end if;
         end if;
      end if;

      AW.Register_Handler_Locked (AW.Job_Net_Wifi_Cmd, Step_Wifi_Cmd'Access);
      AW.Register_Handler_Locked (AW.Job_Net_Apply_Cmd, Step_Net_Apply_Cmd'Access);
      AW.Register_Handler_Locked (AW.Job_Network_Watch, Step_Network_Watch'Access);
   end Init_Network_Workers_Locked;

   procedure Ensure_Registered
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Ensure_Registered is
   begin
      AW.Start;
      AW.Lock;
      if Registered then
         AW.Unlock;
         return;
      end if;
      Registered := True;
      Init_Network_Workers_Locked;
      AW.Unlock;
   end Ensure_Registered;

   function Notif_Fired_Locked (Notif : N.Waitable) return Boolean
   with Pre => AW.Lock_Held;

   function Notif_Fired_Locked (Notif : N.Waitable) return Boolean
   with SPARK_Mode => Off
   is
   begin
      return N.Valid (Notif) and then N.Wait (Notif, N.Now) /= 0;
   end Notif_Fired_Locked;

   procedure Check_Watch_Locked
     (W       : in out Watch;
      Service : CuBit.Handles.Endpoint;
      Now     : Unsigned_64;
      Queued  : out Boolean)
   with Pre  => AW.Lock_Held,
        Post => AW.Lock_Held;

   procedure Check_Watch_Locked
     (W       : in out Watch;
      Service : CuBit.Handles.Endpoint;
      Now     : Unsigned_64;
      Queued  : out Boolean)
   is
   begin
      Queued := False;
      if not CuBit.Handles.Valid (Service) or else W.Pending then
         return;
      end if;
      if not W.Armed and then (W.Retry_At = 0 or else Now >= W.Retry_At) then
         W.Pending := True;
         Queued := True;
      elsif W.Retry_At /= 0 and then Now >= W.Retry_At then
         W.Pending := True;
         Queued := True;
      elsif Notif_Fired_Locked (W.Notif) then
         W.Pending := True;
         Queued := True;
      end if;
   end Check_Watch_Locked;

   procedure Start (Now : Unsigned_64; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Q1, Q2 : Boolean;
   begin
      Ensure_Registered;
      AW.Lock;
      Check_Watch_Locked (Wifi_Watch, Wifi_Endpoint_Locked, Now, Q1);
      Check_Watch_Locked (Net_Watch, Net_Endpoint, Now, Q2);
      if Q1 or else Q2 then
         AW.Set_Pending_Locked (AW.Job_Network_Watch, True);
      end if;
      AW.Unlock;
   end Start;

   function Wifi_Free return Boolean
   with SPARK_Mode => Off
   is
      Result : Boolean;
   begin
      if not Wifi_Granted then
         return False;
      end if;
      AW.Lock;
      Result := not Wifi_Cmd_Busy;
      AW.Unlock;
      return Result;
   end Wifi_Free;

   procedure Store_Passphrase
     (Name     : C.SSID;
      Field    : in out TF.Edit_State;
      Sequence : in out Unsigned_64)
   is
      pragma Unreferenced (Sequence);
      Raw      : constant String := TF.Content (Field);
      Length   : constant Natural := Raw'Length;
      Pass_Tmp : String (1 .. C.Passphrase_Length'Last) := [others => ASCII.NUL];
   begin
      if Length in C.Passphrase_Length then
         Pass_Tmp (1 .. Length) := Raw;
      end if;
      TF.Wipe (Field);

      Ensure_Registered;
      AW.Lock;
      if not Wifi_Granted_Locked
        or else Wifi_Cmd_Busy
        or else Length not in C.Passphrase_Length
        or else not C.Normal (Name)
      then
         Pass_Tmp := [others => ASCII.NUL];
         Wifi_Done := (Done => Store_Passphrase, Delivered => False, OK => False, Why_Not => C.Malformed);
         AW.Set_Ready_Locked (AW.Job_Net_Wifi_Cmd, True);
         AW.Unlock;
         return;
      end if;
      Wifi_Cmd_Busy := True;
      Wifi_Cmd_Req.Kind := Store_Passphrase;
      Wifi_Cmd_Req.Name := Name;
      Wifi_Cmd_Req.Pass_Buf (1 .. Length) := Pass_Tmp (1 .. Length);
      Wifi_Cmd_Req.Pass_Len := Length;
      Pass_Tmp := [others => ASCII.NUL];
      AW.Set_Pending_Locked (AW.Job_Net_Wifi_Cmd, True);
      AW.Unlock;
   end Store_Passphrase;

   procedure Enqueue_Named (What : Wifi_Command; Name : C.SSID)
   with Pre  => not AW.Lock_Held,
        Post => not AW.Lock_Held;

   procedure Enqueue_Named (What : Wifi_Command; Name : C.SSID) is
   begin
      Ensure_Registered;
      AW.Lock;
      if not Wifi_Granted_Locked or else Wifi_Cmd_Busy or else not C.Normal (Name) then
         Wifi_Done := (Done => What, Delivered => False, OK => False, Why_Not => C.Malformed);
         AW.Set_Ready_Locked (AW.Job_Net_Wifi_Cmd, True);
         AW.Unlock;
         return;
      end if;
      Wifi_Cmd_Busy := True;
      Wifi_Cmd_Req.Kind := What;
      Wifi_Cmd_Req.Name := Name;
      Wifi_Cmd_Req.Pass_Len := 0;
      AW.Set_Pending_Locked (AW.Job_Net_Wifi_Cmd, True);
      AW.Unlock;
   end Enqueue_Named;

   procedure Join (Name : C.SSID; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Enqueue_Named (Join, Name);
   end Join;

   procedure Forget (Name : C.SSID; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Enqueue_Named (Forget, Name);
   end Forget;

   procedure Refresh (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Ensure_Registered;
      AW.Lock;
      if Wifi_Granted_Locked and then not Wifi_Cmd_Busy then
         Wifi_Cmd_Busy := True;
         Wifi_Cmd_Req.Kind := Refresh;
         Wifi_Cmd_Req.Pass_Len := 0;
         AW.Set_Pending_Locked (AW.Job_Net_Wifi_Cmd, True);
      end if;
      AW.Unlock;
   end Refresh;

   procedure Take_Wifi_Result (Result : out Wifi_Result) is
   begin
      AW.Lock;
      Result := Wifi_Done;
      Wifi_Done := (others => <>);
      AW.Set_Ready_Locked (AW.Job_Net_Wifi_Cmd, False);
      AW.Unlock;
   end Take_Wifi_Result;

   function Net_Free return Boolean
   with SPARK_Mode => Off
   is
      Result : Boolean;
   begin
      if not Net_Granted then
         return False;
      end if;
      AW.Lock;
      Result := not Net_Cmd_Busy;
      AW.Unlock;
      return Result;
   end Net_Free;

   procedure Apply
     (Name, Source : String;
      DNS_Changed  : Boolean;
      DNS_1, DNS_2 : Unsigned_32;
      Sequence     : in out Unsigned_64)
   is
      pragma Unreferenced (Sequence);
   begin
      Ensure_Registered;
      AW.Lock;
      if not Net_Granted_Locked or else Net_Cmd_Busy then
         Net_Done := (Fresh => True, Delivered => False, OK => False);
         AW.Set_Ready_Locked (AW.Job_Net_Apply_Cmd, True);
         AW.Unlock;
         return;
      end if;
      Net_Cmd_Busy := True;
      Net_Cmd_Req.Active := True;
      Net_Cmd_Req.Name := [others => ' '];
      Net_Cmd_Req.Name (1 .. Name'Length) := Name;
      Net_Cmd_Req.Name_Len := Name'Length;
      Net_Cmd_Req.Source := [others => ' '];
      Net_Cmd_Req.Source (1 .. Source'Length) := Source;
      Net_Cmd_Req.Source_Len := Source'Length;
      Net_Cmd_Req.DNS_Changed := DNS_Changed;
      Net_Cmd_Req.DNS_1 := DNS_1;
      Net_Cmd_Req.DNS_2 := DNS_2;
      AW.Set_Pending_Locked (AW.Job_Net_Apply_Cmd, True);
      AW.Unlock;
   end Apply;

   procedure Take_Net_Result (Result : out Net_Result) is
   begin
      AW.Lock;
      Result := Net_Done;
      Net_Done := (others => <>);
      AW.Set_Ready_Locked (AW.Job_Net_Apply_Cmd, False);
      AW.Unlock;
   end Take_Net_Result;

   procedure Take_Wifi (Report : out WR.Report; Have, Fresh : out Boolean) is
   begin
      AW.Lock;
      Report := Wifi_Value;
      Have := Wifi_Watch.Shown;
      Fresh := Wifi_Watch.Fresh;
      Wifi_Watch.Fresh := False;
      AW.Set_Ready_Locked (AW.Job_Network_Watch, Net_Watch.Fresh);
      AW.Unlock;
   end Take_Wifi;

   procedure Take_Net (Report : out NMR.Report; Have, Fresh : out Boolean) is
   begin
      AW.Lock;
      Report := Net_Value;
      Have := Net_Watch.Shown;
      Fresh := Net_Watch.Fresh;
      Net_Watch.Fresh := False;
      AW.Set_Ready_Locked (AW.Job_Network_Watch, Wifi_Watch.Fresh);
      AW.Unlock;
   end Take_Net;

   procedure Stop is
   begin
      AW.Lock;
      Wifi_Cmd_Req.Pass_Buf := [others => ASCII.NUL];
      Wifi_Cmd_Req.Kind := None;
      Net_Cmd_Req.Active := False;
      Wifi_Watch.Pending := False;
      Net_Watch.Pending := False;
      AW.Set_Pending_Locked (AW.Job_Net_Wifi_Cmd, False);
      AW.Set_Pending_Locked (AW.Job_Net_Apply_Cmd, False);
      AW.Set_Pending_Locked (AW.Job_Network_Watch, False);
      AW.Set_Ready_Locked (AW.Job_Net_Wifi_Cmd, False);
      AW.Set_Ready_Locked (AW.Job_Net_Apply_Cmd, False);
      AW.Set_Ready_Locked (AW.Job_Network_Watch, False);
      AW.Unlock;
   end Stop;
end Desktop_Network_Refresh;
