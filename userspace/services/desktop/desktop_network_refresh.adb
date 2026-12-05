------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Net_Manager_Control;
with CuBit.Startup_Tables;
with Desktop_Endpoints;
with Desktop_Status_Machines;

package body Desktop_Network_Refresh is
   use Interfaces;
   use CuBit.Messages;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   package SM renames Desktop_Status_Machines;
   package WR renames CuBit.Wifi_Report;
   package NMR renames CuBit.Net_Manager_Report;
   package NMC renames CuBit.Net_Manager_Control;
   package TF renames CuBit.UI.Editor;
   use type N.ABI.Outcome;

   Reply_OK  : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_OK;
   Reply_Err : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_Error;
   Page_Bytes : constant := 4_096;
   pragma Compile_Time_Error
     (C.Page_Bytes /= Page_Bytes or else NMC.Page_Bytes /= Page_Bytes, "one page each");

   type Wifi_Words is array (WR.Word_Index) of Unsigned_32 with Volatile_Components;

   function Request (Label : Unsigned_32; Length : Natural; W0, W1, W2, W3 : Unsigned_64 := 0)
     return Message is
     ((tag => (label => Label, length => Unsigned_8 (Length), protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>));

   ---------------------------------------------------------------------------
   --  Watches (IPC rev 2 leaf notifications + non-blocking Watch Call_With)
   ---------------------------------------------------------------------------
   type Watch is record
      Notif    : N.Waitable := N.No_Waitable;
      Buf      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Armed    : Boolean := False;
      Shown    : Boolean := False;
      Seen     : Unsigned_32 := 0;
      Fresh    : Boolean := False;
      Retry_At : Unsigned_64 := 0;
   end record;
   Wifi_Watch, Net_Watch : Watch;
   Wifi_Value : WR.Report;
   Net_Value  : NMR.Report;

   function Wifi_Endpoint return CuBit.Handles.Endpoint is (Desktop_Endpoints.Wifi_Service);
   function Net_Endpoint return CuBit.Handles.Endpoint is (Desktop_Endpoints.Net_Manager);
   function Wifi_Granted return Boolean is (CuBit.Handles.Valid (Wifi_Endpoint));
   function Net_Granted return Boolean is (CuBit.Handles.Valid (Net_Endpoint));

   function Read_Wifi (W : in out Watch) return Boolean is
      Words : Wifi_Words with Import, Address => W.Buf.Base;
      Copy : WR.Words;
   begin
      for I in Copy'Range loop
         Copy (I) := Words (I);
      end loop;
      declare
         D : constant WR.Decoded_Report := WR.Decode (Copy);
      begin
         if D.Valid then
            Wifi_Value := D.Item;
            W.Seen := D.Item.Generation;
         end if;
         return D.Valid;
      end;
   end Read_Wifi;

   function Read_Net (W : in out Watch) return Boolean is
      Words : NMR.Words with Import, Volatile, Address => W.Buf.Base;
      Copy : constant NMR.Words := Words;
      D : constant NMR.Decoded_Report := NMR.Decode (Copy);
   begin
      if D.Valid then
         Net_Value := D.Item;
         W.Seen := D.Item.Generation;
      end if;
      return D.Valid;
   end Read_Net;

   procedure Poll_Watch
     (W : in out Watch; Service : CuBit.Handles.Endpoint; Label : Unsigned_32;
      Badge : Unsigned_64; Is_Wifi : Boolean; Now : Unsigned_64)
   is
      Waker : N.Waker := N.No_Waker;
      Msg : Message;
      Res : HIPC.Call_Result;
      Created, Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if not CuBit.Handles.Valid (Service) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (W.Buf) then
         CuBit.Memory_Loans.Create_Mapped (1, W.Buf, Created);
         if not Created then
            W.Retry_At := Now + SM.Retry_Ms;
            return;
         end if;
         W.Seen := 0;
      end if;
      if not N.Valid (W.Notif) then
         if N.Create (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text),
                      W.Notif) = N.ABI.Ok
         then
            if N.Bind_Leaf_To_Thread (W.Notif, Badge) /= N.ABI.Ok then
               Ignore_Close := N.Close (W.Notif);
               W.Notif := N.No_Waitable;
            end if;
         end if;
      end if;
      if not N.Valid (W.Notif)
        or else N.Mint_Waker (W.Notif, 1, Grant => False, Result => Waker) /= N.ABI.Ok
      then
         W.Retry_At := Now + SM.Retry_Ms;
         return;
      end if;
      Msg := Request (Label, 2, 0, Unsigned_64 (W.Seen));
      Res := HIPC.Call_With
        (Service, Msg, Deadline_After (1_000),
         [1 => HIPC.Moved (Waker), 2 => CuBit.Memory_Loans.Lend (W.Buf, Writable => True)], 0);
      if not Res.Sent_Taken then
         Ignore_Close := N.Close (Waker);
      end if;
      if not Res.Answered or else Res.Tag.label /= Reply_OK then
         if W.Shown then
            W.Shown := False;
            W.Fresh := True;
         end if;
         W.Retry_At := Now + SM.Retry_Ms;
         return;
      end if;
      W.Armed := True;
      W.Retry_At := 0;
      if Msg.words (0) /= Unsigned_64 (W.Seen) then
         if (if Is_Wifi then Read_Wifi (W) else Read_Net (W)) then
            W.Shown := True;
            W.Fresh := True;
         end if;
      end if;
   end Poll_Watch;

   procedure Keep
     (W : in out Watch; Service : CuBit.Handles.Endpoint; Label : Unsigned_32;
      Badge : Unsigned_64; Is_Wifi : Boolean; Now : Unsigned_64)
   is
   begin
      if not CuBit.Handles.Valid (Service) then
         return;
      end if;
      if not W.Armed and then (W.Retry_At = 0 or else Now >= W.Retry_At) then
         Poll_Watch (W, Service, Label, Badge, Is_Wifi, Now);
      elsif W.Retry_At /= 0 and then Now >= W.Retry_At then
         Poll_Watch (W, Service, Label, Badge, Is_Wifi, Now);
      elsif N.Valid (W.Notif) and then N.Wait (W.Notif, N.Now) /= 0 then
         Poll_Watch (W, Service, Label, Badge, Is_Wifi, Now);
      end if;
   end Keep;

   procedure Start (Now : Unsigned_64; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Keep (Wifi_Watch, Wifi_Endpoint, C.Label (C.Watch), 16#20#, True, Now);
      Keep (Net_Watch, Net_Endpoint, NMC.Label (NMC.Watch), 16#40#, False, Now);
   end Start;

   ---------------------------------------------------------------------------
   --  Wi-Fi commands (synchronous capCall)
   ---------------------------------------------------------------------------
   Wifi_Done : Wifi_Result;
   Net_Done  : Net_Result;

   function Wifi_Free return Boolean is (Wifi_Granted);

   procedure Send_Wifi (What : Wifi_Command; Msg : Message) is
      Work : Message := Msg;
      Tag : MessageTag;
      Delivered, OK : Boolean;
   begin
      if not Wifi_Granted then
         Wifi_Done := (Done => What, Delivered => False, OK => False, Why_Not => C.Malformed);
         return;
      end if;
      Tag := capCall (Wifi_Endpoint, Work, Deadline_After (2_000));
      Delivered := Tag /= NULL_TAG;
      OK := Delivered and then Tag.label = Reply_OK;
      Wifi_Done :=
        (Done => What, Delivered => Delivered, OK => OK,
         Why_Not => (if Delivered and then Tag.label = Reply_Err and then Work.words (0) in 1 .. 7
                     then C.Refusal'Enum_Val (Work.words (0)) else C.Malformed));
   end Send_Wifi;

   procedure Store_Passphrase (Name : C.SSID; Field : in out TF.Edit_State; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Length : constant Natural := TF.Length (Field);
      Buf : CuBit.Memory_Loans.Buffer;
      Lent : Boolean;
      Work : Message;
      Tag : MessageTag;
      Delivered, OK : Boolean;
   begin
      if not Wifi_Free or else Length not in C.Passphrase_Length or else not C.Normal (Name) then
         TF.Wipe (Field);
         Wifi_Done := (Done => Store_Passphrase, Delivered => False, OK => False, Why_Not => C.Malformed);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         TF.Wipe (Field);
         Wifi_Done := (Done => Store_Passphrase, Delivered => False, OK => False, Why_Not => C.Malformed);
         return;
      end if;
      declare
         Text : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         for I in 1 .. Name.Length loop
            Text (I) := Character'Val (Name.Octets (I));
         end loop;
         Text (Name.Length + 1 .. Name.Length + Length) := TF.Content (Field);
         TF.Wipe (Field);
         Work := Request (C.Label (C.Set_Passphrase), 3, 0, 0, C.Lengths_Word (Name.Length, Length));
         Tag := CuBit.Memory_Loans.Call_Lending
           (Wifi_Endpoint, Work, Buf, Writable => False, Deadline => Deadline_After (2_000));
         Text := [others => ASCII.NUL];
      end;
      CuBit.Memory_Loans.Close (Buf);
      Delivered := Tag /= NULL_TAG;
      OK := Delivered and then Tag.label = Reply_OK;
      Wifi_Done :=
        (Done => Store_Passphrase, Delivered => Delivered, OK => OK,
         Why_Not => (if Delivered and then Tag.label = Reply_Err and then Work.words (0) in 1 .. 7
                     then C.Refusal'Enum_Val (Work.words (0)) else C.Malformed));
   end Store_Passphrase;

   procedure Named (What : Wifi_Command; Label : Unsigned_32; Name : C.SSID) is
   begin
      if not Wifi_Free or else not C.Normal (Name) then
         Wifi_Done := (Done => What, Delivered => False, OK => False, Why_Not => C.Malformed);
         return;
      end if;
      declare
         W : constant C.Words4 := C.Encode (Name);
      begin
         Send_Wifi (What, Request (Label, C.SSID_Words, W (0), W (1), W (2), W (3)));
      end;
   end Named;

   procedure Join (Name : C.SSID; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Named (Join, C.Label (C.Join), Name);
   end Join;

   procedure Forget (Name : C.SSID; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Named (Forget, C.Label (C.Forget), Name);
   end Forget;

   procedure Refresh (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      if Wifi_Free then
         Send_Wifi (Refresh, Request (C.Label (C.Refresh), 0));
      end if;
   end Refresh;

   procedure Take_Wifi_Result (Result : out Wifi_Result) is
   begin
      Result := Wifi_Done;
      Wifi_Done := (others => <>);
   end Take_Wifi_Result;

   ---------------------------------------------------------------------------
   --  netmgr commands (synchronous capCall)
   ---------------------------------------------------------------------------
   function Net_Free return Boolean is (Net_Granted);

   procedure Apply (Name, Source : String; DNS_Changed : Boolean; DNS_1, DNS_2 : Unsigned_32;
                    Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Buf : CuBit.Memory_Loans.Buffer;
      Lent : Boolean;
      Msg : Message;
      Tag : MessageTag;
      Delivered, OK : Boolean;
   begin
      if not Net_Free then
         Net_Done := (Fresh => True, Delivered => False, OK => False);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Net_Done := (Fresh => True, Delivered => False, OK => False);
         return;
      end if;
      declare
         Text : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         Text (1 .. Name'Length) := Name;
         Text (Name'Length + 1 .. Name'Length + Source'Length) := Source;
         Msg := Request (NMC.Label (NMC.Apply), 2, 0,
                         NMC.Lengths_Word (Name'Length, Source'Length));
         Tag := CuBit.Memory_Loans.Call_Lending
           (Net_Endpoint, Msg, Buf, Writable => False, Deadline => Deadline_After (2_000));
         Text := [others => ASCII.NUL];
      end;
      CuBit.Memory_Loans.Close (Buf);
      Delivered := Tag /= NULL_TAG;
      OK := Delivered and then Tag.label = Reply_OK;
      if OK and then DNS_Changed then
         Msg := Request (NMC.Label (NMC.Set_DNS), 3, Unsigned_64 (DNS_1), Unsigned_64 (DNS_2),
                         Unsigned_64 (NMC.DNS_Choice'Enum_Rep
                           (if DNS_1 = 0 then NMC.Use_Settings else NMC.Use_These)));
         Tag := capCall (Net_Endpoint, Msg, Deadline_After (2_000));
         Delivered := Tag /= NULL_TAG;
         OK := Delivered and then Tag.label = Reply_OK;
      end if;
      Net_Done := (Fresh => True, Delivered => Delivered, OK => OK);
   end Apply;

   procedure Take_Net_Result (Result : out Net_Result) is
   begin
      Result := Net_Done;
      Net_Done := (others => <>);
   end Take_Net_Result;

   procedure Take_Wifi (Report : out WR.Report; Have, Fresh : out Boolean) is
   begin
      Report := Wifi_Value;
      Have := Wifi_Watch.Shown;
      Fresh := Wifi_Watch.Fresh;
      Wifi_Watch.Fresh := False;
   end Take_Wifi;

   procedure Take_Net (Report : out NMR.Report; Have, Fresh : out Boolean) is
   begin
      Report := Net_Value;
      Have := Net_Watch.Shown;
      Fresh := Net_Watch.Fresh;
      Net_Watch.Fresh := False;
   end Take_Net;
end Desktop_Network_Refresh;
