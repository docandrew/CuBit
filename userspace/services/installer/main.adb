------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  installer.svc (SYS-001): lists disks and installs CuBit to one. It
--  alone holds disk-install (startup-approved authority); its clients ask
--  through CuBit.Installer_Protocol. The install itself is the System_Install
--  library (userspace/lib/disk-install): partition, format, fill the
--  storehouse, generation 1, verify, and the ESP's boot sector last
--  (SYS-002). This service only answers the protocol: Install answers at
--  once and the install runs in this loop's place; between the library's
--  device requests the service keeps answering (Install_Status: how far it
--  is, with its step; another Install: Busy; Disk_Info: Reply_Busy while
--  the disk is held). Every step and refusal is logged.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System;
with CuBit.Control_Events;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Block_Devices;
with CuBit.Device_Identities;
with CuBit.Installer_Protocol; use CuBit.Installer_Protocol;
with CuBit.Logging;
with CuBit.Log_Records;
with System_Install;
with Startup;

procedure Main is
   Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);

   procedure Log (Text : String) is
      Made : constant CuBit.Log_Records.Decoded := CuBit.Log_Records.Make ("installer: " & Text);
      Submitted : Boolean;
   begin
      debugPrint ("installer: " & Text & ASCII.LF);
      if Made.Success then
         CuBit.Logging.Emit (Logger, Made.Value, Submitted);
      end if;
   end Log;

   --  The first status query an install answers while it runs is logged:
   --  the service answering during an install is visible.
   Answered_While_Installing : Boolean := False;
   procedure Serve;

   package Installs is new System_Install (Serve, Log);

   procedure Answer (To : Process_ID; Label : Unsigned_32; Words : MessageWords; Length : Unsigned_8) is
      Ignore : Unsigned_64;
   begin
      Ignore := reply (To, (tag => (label => Label, length => Length, protocol => 0, ipc => <>,
                                    reserved => 0),
                            authorityTag => 0, words => Words, senderDomain => <>));
   end Answer;

   --  The client's lent CAP_MEMORY page, mapped for the request.
   procedure Borrow
     (From : Process_ID; Writable : Boolean;
      Where : out System.Address; Valid : out Boolean;
      Mem : out CuBit.Handles.Memory_Objects.Memory) is
      Mapped_Bytes : Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered
        (From, Page_Bytes, Writable, Mem, Where, Mapped_Bytes, Valid);
   end Borrow;

   procedure Give_Back (Mem : in out CuBit.Handles.Memory_Objects.Memory) is
   begin
      CuBit.Memory_Loans.Close_Mapped (Mem);
   end Give_Back;

   procedure Handle_Disk_Info (From : Process_ID; Request : Message) is
      Number : constant Unsigned_64 := Request.words (0);
      Where : System.Address;
      Valid, Found, Known : Boolean;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Description : CuBit.Block_Devices.Device_Description;
      Identity : CuBit.Device_Identities.Identity;
   begin
      if Number > Unsigned_64 (Disk_Ordinal'Last) then
         Answer (From, Reply_No_Device, [0, 0, 0, 0], 1);
         return;
      end if;
      Installs.Look (Disk_Ordinal (Number), Found, Description, Identity, Known);
      if not Found then
         Answer (From, Reply_No_Device, [0, 0, 0, 0], 1);
         return;
      end if;
      Borrow (From, True, Where, Valid, Mem);
      if not Valid then
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
         return;
      end if;
      declare
         Target : Page with Import, Address => Where;
      begin
         Target := Encode_Disk
           ((Blocks => Description.blockCount,
             Block_Size => Description.logicalBlockSize,
             Identity => Identity));
      end;
      Give_Back (Mem);
      Answer (From, Reply_OK, [Number, 0, 0, 0], 1);
   end Handle_Disk_Info;

   --  Install answers at once (Start_Result), then installs; the outcome
   --  is Install_Status's to tell.
   procedure Handle_Install (From : Process_ID; Request : Message) is
      pragma Unreferenced (Request);
      Where : System.Address;
      Valid : Boolean;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Item : Install_Request;
      Outcome : Install_Outcome := Bad_Request;
      Proof : Identity_Proof := Serial_Number;
   begin
      Borrow (From, False, Where, Valid, Mem);
      if Valid then
         declare
            Source : constant Page with Import, Address => Where;
            Copy : constant Page := Source;   --  copied, then checked
         begin
            Give_Back (Mem);
            Decode_Install (Copy, Item, Valid);
         end;
      end if;
      if not Valid then
         Log ("install refused or failed: " & Installs.Outcome_Name (Bad_Request));
         Answer (From, Reply_OK, [Unsigned_64 (Start_Result'Enum_Rep (Rejected)), 0, 0, 0], 1);
         return;
      end if;
      Answer (From, Reply_OK, [Unsigned_64 (Start_Result'Enum_Rep (Started)), 0, 0, 0], 1);
      Answered_While_Installing := False;
      Installs.Run (Item, Outcome, Proof);
      Log ("install " & (case Outcome is
                           when Installed => "done",
                           when others => "refused or failed") &
           ": " & Installs.Outcome_Name (Outcome));
   end Handle_Install;

   procedure Handle_Status (From : Process_ID) is
      Now : constant Install_Progress := Installs.Progress;
      Encoded : constant Status_Words := Encode_Status (Now);
   begin
      if Installs.Running and then not Answered_While_Installing then
         Answered_While_Installing := True;
         Log ("status answered during the install:" & Now.Files_Done'Image & " of" &
              Now.Files'Image & " files");
      end if;
      Answer (From, Reply_OK, [Encoded (0), Encoded (1), Encoded (2), Encoded (3)], Status_Words'Length);
   end Handle_Status;

   procedure Handle_Seed_Vault (From : Process_ID; Request : Message) is
      Len   : constant Unsigned_64 := Request.words (0);
      Kind  : constant Unsigned_64 := Request.words (1);
      Where : System.Address;
      Valid : Boolean;
      Mem   : CuBit.Handles.Memory_Objects.Memory;
   begin
      if Kind not in Seed_Kind_Vault | Seed_Kind_System then
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
         return;
      end if;
      if Len = 0 then
         declare
            Empty : constant Byte_Array (1 .. 0) := [];
         begin
            if Kind = Seed_Kind_System then
               Installs.Set_System_Vault_Seed (Empty);
            else
               Installs.Set_Vault_Seed (Empty);
            end if;
         end;
         Answer (From, Reply_OK, [0, 0, 0, 0], 1);
         return;
      end if;
      if Len < 128 or else Len > Page_Bytes then
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
         return;
      end if;
      Borrow (From, False, Where, Valid, Mem);
      if not Valid then
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
         return;
      end if;
      declare
         Src : constant Byte_Array (1 .. Natural (Len)) with Import, Address => Where;
         Copy : constant Byte_Array (1 .. Natural (Len)) := Src;
      begin
         Give_Back (Mem);
         --  Sanity-check CBVT v2 magic ("CBVT", ver 2) before staging opaque ciphertext.
         if Copy (1) /= Character'Pos ('C') or else Copy (2) /= Character'Pos ('B')
           or else Copy (3) /= Character'Pos ('V') or else Copy (4) /= Character'Pos ('T')
           or else Copy (5) /= 2
         then
            Answer (From, Reply_Error, [0, 0, 0, 0], 1);
            return;
         end if;
         if Kind = Seed_Kind_System then
            Installs.Set_System_Vault_Seed (Copy);
            Log ("staged opaque CBVT v2 Tier_System Wi-Fi seed (" & Natural'Image (Natural (Len)) & " bytes)");
         else
            Installs.Set_Vault_Seed (Copy);
            Log ("staged opaque CBVT v2 Tier_Vault seed (" & Natural'Image (Natural (Len)) & " bytes)");
         end if;
         Answer (From, Reply_OK, [Len, 0, 0, 0], 1);
      end;
   end Handle_Seed_Vault;

   procedure Dispatch (From : Process_ID; Request : Message) is
   begin
      if Request.tag.length /= Request_Words then
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
      elsif Request.tag.label = Install_Status then
         Handle_Status (From);
      elsif Installs.Running and then Request.tag.label = Disk_Info then
         Answer (From, Reply_Busy, [0, 0, 0, 0], 1);
      elsif Installs.Running and then Request.tag.label = Install then
         Answer (From, Reply_OK, [Unsigned_64 (Start_Result'Enum_Rep (Busy)), 0, 0, 0], 1);
      elsif Request.tag.label = Disk_Info then
         Handle_Disk_Info (From, Request);
      elsif Request.tag.label = Seed_Vault then
         if Installs.Running then
            Answer (From, Reply_Busy, [0, 0, 0, 0], 1);
         else
            Handle_Seed_Vault (From, Request);
         end if;
      elsif Request.tag.label = Install then
         Handle_Install (From, Request);
      else
         Answer (From, Reply_Error, [0, 0, 0, 0], 1);
      end if;
   end Dispatch;

   procedure Serve is
      From : Process_ID;
      Request : Message;
      Found : Boolean;
   begin
      loop
         Poll_Any_Ipc (From, Request, Found);
         exit when not Found;
         Dispatch (From, Request);
      end loop;
   end Serve;

   From : Process_ID;
   Request : Message;
   Found : Boolean;
   Stop_Requested : Boolean := False;
   Ignore : Unsigned_64;
   Ignored_Activity : Activity_Result;
begin
   CuBit.Handles.IPC.Accept_Handles (4);
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Installs.Initialize
     ((Disk_Install => Startup.Disk_Install, Filesystem => Startup.Filesystem, Clock => Startup.Clock));
   Ignore := registerDriver (Service_Role, Startup.Registration);
   Log ("registered");
   loop
      declare
         use type CuBit.Control_Events.Event_Kind;
         use type CuBit.Control_Events.Control_Kind;
         Ev_Sender : Process_ID;
         Ev_Msg    : Message;
      begin
         while Poll_Event (Ev_Msg, Ev_Sender) loop
            if Ev_Sender = No_Process and then Ev_Msg.tag.label = CuBit.Control_Events.Control_Label then
               declare
                  Ev : constant CuBit.Control_Events.Event :=
                    CuBit.Control_Events.Decode
                      (Ev_Msg.tag.label, Ev_Msg.tag.length,
                       Ev_Msg.words (0), Ev_Msg.words (1), Ev_Msg.words (2));
               begin
                  if Ev.Kind = CuBit.Control_Events.Control and then Ev.Control = CuBit.Control_Events.Stop then
                     Stop_Requested := True;
                  end if;
               end;
            end if;
         end loop;
      end;
      exit when Stop_Requested;
      Poll_Any_Ipc (From, Request, Found);
      if not Found then
         Ignored_Activity := Wait_For_Activity_Until (Wait_Forever);
         exit when Ignored_Activity = Unavailable;
      else
         Dispatch (From, Request);
      end if;
   end loop;
   if Stop_Requested then
      Log ("stop requested; exiting cleanly");
   end if;
end Main;
