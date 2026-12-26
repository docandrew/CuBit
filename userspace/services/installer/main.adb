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
with Interfaces; use Interfaces;
with System;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Installer;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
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
   package F  renames CuBit.Foundation;
   package CI renames CuBit.Foundation.Contracts.Installer;
   package RT renames CuBit.Foundation.Runtime;

   Max_Handles : constant Natural := 4;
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

   procedure Answer
     (To     : Process_ID;
      Label  : Unsigned_32;
      Length : Unsigned_8;
      W0     : Unsigned_64 := 0;
      W1     : Unsigned_64 := 0;
      W2     : Unsigned_64 := 0;
      W3     : Unsigned_64 := 0)
   is
   begin
      RT.Reply_Message
        (To     => To,
         Label  => F.Operation_Label (Label),
         Length => Length,
         W0     => W0,
         W1     => W1,
         W2     => W2,
         W3     => W3);
   end Answer;

   --  The client's lent CAP_MEMORY page, mapped per the shared Operation_Contract.
   procedure Borrow
     (From   : Process_ID;
      Op     : CI.Op_Kind;
      Where  : out System.Address;
      Mapped : out Unsigned_64;
      Valid  : out Boolean;
      Mem    : out CuBit.Handles.Memory_Objects.Memory)
   is
      C : constant F.Operation_Contract := CI.Contract (Op);
   begin
      CuBit.Memory_Loans.Map_Offered
        (From         => From,
         Min_Bytes    => Unsigned_64 (C.Min_Loan_Bytes),
         Writable     => F.Loan_Writable (C.Loan),
         Mem          => Mem,
         Base         => Where,
         Mapped_Bytes => Mapped,
         OK           => Valid);
   end Borrow;

   procedure Give_Back (Mem : in out CuBit.Handles.Memory_Objects.Memory) is
   begin
      CuBit.Memory_Loans.Close_Mapped (Mem);
   end Give_Back;

   procedure Handle_Disk_Info (From : Process_ID; Request : Message) is
      Number : constant Unsigned_64 := Request.words (0);
      Where  : System.Address;
      Mapped : Unsigned_64;
      Valid, Found, Known : Boolean;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Description : CuBit.Block_Devices.Device_Description;
      Identity : CuBit.Device_Identities.Identity;
   begin
      if Number > Unsigned_64 (Disk_Ordinal'Last) then
         Answer (From, Reply_No_Device, 1);
         return;
      end if;
      Installs.Look (Disk_Ordinal (Number), Found, Description, Identity, Known);
      if not Found then
         Answer (From, Reply_No_Device, 1);
         return;
      end if;
      Borrow (From, CI.Op_Disk_Info, Where, Mapped, Valid, Mem);
      if not Valid or else Mapped < Unsigned_64 (Page_Bytes) then
         if Valid then
            Give_Back (Mem);
         end if;
         Answer (From, Reply_Error, 1);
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
      Answer (From, Reply_OK, 1, W0 => Number);
   end Handle_Disk_Info;

   --  Install answers at once (Start_Result), then installs; the outcome
   --  is Install_Status's to tell.
   procedure Handle_Install (From : Process_ID; Request : Message) is
      pragma Unreferenced (Request);
      Where  : System.Address;
      Mapped : Unsigned_64;
      Valid  : Boolean;
      Mem    : CuBit.Handles.Memory_Objects.Memory;
      Item   : Install_Request;
      Outcome : Install_Outcome := Bad_Request;
      Proof  : Identity_Proof := Serial_Number;
   begin
      Borrow (From, CI.Op_Install, Where, Mapped, Valid, Mem);
      if Valid and then Mapped >= Unsigned_64 (Page_Bytes) then
         declare
            Source : constant Page with Import, Address => Where;
            Copy   : constant Page := Source;   --  copied, then checked
         begin
            Give_Back (Mem);
            Decode_Install (Copy, Item, Valid);
         end;
      elsif Valid then
         Give_Back (Mem);
         Valid := False;
      end if;
      RT.Drain_Carried_Handles (From, Max_Handles);
      if not Valid then
         Log ("install refused or failed: " & Installs.Outcome_Name (Bad_Request));
         Answer (From, Reply_OK, 1, W0 => Unsigned_64 (Start_Result'Enum_Rep (Rejected)));
         return;
      end if;
      Answer (From, Reply_OK, 1, W0 => Unsigned_64 (Start_Result'Enum_Rep (Started)));
      Answered_While_Installing := False;
      Installs.Run (Item, Outcome, Proof);
      Log ("install " & (case Outcome is
                           when Installed => "done",
                           when others => "refused or failed") &
           ": " & Installs.Outcome_Name (Outcome));
   end Handle_Install;

   procedure Handle_Status (From : Process_ID) is
      Now     : constant Install_Progress := Installs.Progress;
      Encoded : constant Status_Words := Encode_Status (Now);
   begin
      if Installs.Running and then not Answered_While_Installing then
         Answered_While_Installing := True;
         Log ("status answered during the install:" & Now.Files_Done'Image & " of" &
              Now.Files'Image & " files");
      end if;
      Answer
        (From,
         Reply_OK,
         Status_Words'Length,
         W0 => Encoded (0),
         W1 => Encoded (1),
         W2 => Encoded (2),
         W3 => Encoded (3));
   end Handle_Status;

   procedure Handle_Seed_Vault (From : Process_ID; Request : Message) is
      Len    : constant Unsigned_64 := Request.words (0);
      Kind   : constant Unsigned_64 := Request.words (1);
      Where  : System.Address;
      Mapped : Unsigned_64;
      Valid  : Boolean;
      Mem    : CuBit.Handles.Memory_Objects.Memory;
   begin
      if Kind not in Seed_Kind_Vault | Seed_Kind_System then
         Answer (From, Reply_Error, 1);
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
         Answer (From, Reply_OK, 1);
         return;
      end if;
      if Len < 128 or else Len > Page_Bytes then
         Answer (From, Reply_Error, 1);
         return;
      end if;
      Borrow (From, CI.Op_Seed_Vault, Where, Mapped, Valid, Mem);
      if not Valid or else Mapped < Len then
         if Valid then
            Give_Back (Mem);
         end if;
         Answer (From, Reply_Error, 1);
         return;
      end if;
      declare
         Src  : constant Byte_Array (1 .. Natural (Len)) with Import, Address => Where;
         Copy : constant Byte_Array (1 .. Natural (Len)) := Src;
      begin
         Give_Back (Mem);
         --  Sanity-check CBVT v2 magic ("CBVT", ver 2) before staging opaque ciphertext.
         if Copy (1) /= Character'Pos ('C') or else Copy (2) /= Character'Pos ('B')
           or else Copy (3) /= Character'Pos ('V') or else Copy (4) /= Character'Pos ('T')
           or else Copy (5) /= 2
         then
            Answer (From, Reply_Error, 1);
            return;
         end if;
         if Kind = Seed_Kind_System then
            Installs.Set_System_Vault_Seed (Copy);
            Log ("staged opaque CBVT v2 Tier_System Wi-Fi seed (" & Natural'Image (Natural (Len)) & " bytes)");
         else
            Installs.Set_Vault_Seed (Copy);
            Log ("staged opaque CBVT v2 Tier_Vault seed (" & Natural'Image (Natural (Len)) & " bytes)");
         end if;
         Answer (From, Reply_OK, 1, W0 => Len);
      end;
   end Handle_Seed_Vault;

   procedure Handle_Installer_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Op    : CI.Op_Kind;
      Found : Boolean;
   begin
      if Request.tag.length /= Request_Words then
         Answer (From, Reply_Error, 1);
         return;
      end if;
      CI.Lookup_Op (F.Operation_Label (Request.tag.label), Found, Op);
      if not Found then
         Answer (From, Reply_Error, 1);
         return;
      end if;
      case Op is
         when CI.Op_Install_Status =>
            Handle_Status (From);
         when CI.Op_Disk_Info =>
            if Installs.Running then
               Answer (From, Reply_Busy, 1);
            else
               Handle_Disk_Info (From, Request);
            end if;
         when CI.Op_Seed_Vault =>
            if Installs.Running then
               Answer (From, Reply_Busy, 1);
            else
               Handle_Seed_Vault (From, Request);
            end if;
         when CI.Op_Install =>
            if Installs.Running then
               Answer (From, Reply_OK, 1, W0 => Unsigned_64 (Start_Result'Enum_Rep (Busy)));
            else
               Handle_Install (From, Request);
            end if;
      end case;
   end Handle_Installer_Request;

   procedure Serve is
      From    : Process_ID;
      Request : Message;
      Found   : Boolean;
      Dummy   : Boolean := False;
   begin
      loop
         RT.Serve_Control_Events;
         RT.Poll_Request (From, Request, Found);
         exit when not Found;
         if From /= No_Process then
            Handle_Installer_Request (From, Request, Dummy);
            RT.Drain_Carried_Handles (From, Max_Handles);
         end if;
      end loop;
   end Serve;

   procedure Init_Installer (OK : out Boolean) is
   begin
      Installs.Initialize
        ((Disk_Install => Startup.Disk_Install,
          Filesystem   => Startup.Filesystem,
          Clock        => Startup.Clock));
      OK := True;
   end Init_Installer;

   procedure On_Installer_Registered is
   begin
      Log ("registered");
   end On_Installer_Registered;

   procedure Quiesce_Installer is
   begin
      if RT.Stop_Requested then
         Log ("stop requested; exiting cleanly");
      end if;
   end Quiesce_Installer;

   package Installer_Service is new CuBit.Foundation.Service
     (Service_Role              => F.Role_ID (CuBit.Installer_Protocol.Service_Role),
      Max_Carried_Handles       => Max_Handles,
      Route_Console_To_Logstore => True,
      Init                      => Init_Installer,
      On_Registered             => On_Installer_Registered,
      Handle_Request            => Handle_Installer_Request,
      Quiesce                   => Quiesce_Installer);
begin
   Installer_Service.Run (Startup.Registration);
end Main;
