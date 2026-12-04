------------------------------------------------------------------------------
--  CuBit Trust Domain Slice 4 live KVM verification probe (CTX-001)
--
--  Runs in procmgr's place (headless --test domain-slice4) and verifies LIVE:
--    1. Broker File Picker ("Powerbox", file-picker.app) in System_Domain:
--       * Direct filesystem confinement (Web cannot open Work files)
--       * High -> Low (Work Rank 1 -> Web Rank 0) pick WITHOUT Guard -> DENIED
--       * High -> Low (Work Rank 1 -> Web Rank 0) pick WITH Guard -> RO
--         CAP_MEMORY snapshot containing exact file bytes, refusing Writable
--         map AND refusing Re-grant, while direct FS access stays blocked
--       * Peer-rank cross-domain (Work Rank 1 -> Personal Rank 1) -> RO snapshot
--         without requiring Guard
--       * Same-domain pick (Work -> Work with Write) -> Reply_Pick_Path (RW)
--       * Unconfirmed / Cancelled pick -> Reply_Pick_Cancelled
--       * Frozen source / Frozen dest -> Reply_Pick_Denied
--       * Non-System forgery of Op_Pick_Headless_Select -> Reply_Broker_Denied
--    2. Kernel Shielded Switch_Controller & Microarchitectural Hygiene:
--       * Multi-CPU ping-pong across Work (unshielded), Web (Shielded), and
--         Vault (Shielded) domains
--       * Domain_ABI.Stats_Label confirms Shielded scrub count > 0 and
--         L1D flush count > 0 with zero faults on live KVM.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with Capability_ABI;
with Domain_ABI;
with Domain_Control_ABI;
with Domain_Identities;
with CuBit.File_Access;
with CuBit.File_Picker_Protocol;
with CuBit.Filesystems;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.Boot_Roots;
with CuBit.Handles.Control;
with CuBit.Handles.Domains;
with CuBit.Handles.IPC;
with CuBit.Handles.Test_Consoles;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Launch_Envelopes;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.Startup_Tables;
with CuBit.Waits;

procedure Main is
   package DA   renames Domain_ABI;
   package DCA  renames Domain_Control_ABI;
   package DI   renames Domain_Identities;
   package Dom  renames CuBit.Handles.Domains;
   package FA   renames CuBit.File_Access;
   package FPP  renames CuBit.File_Picker_Protocol;
   package FS   renames CuBit.Filesystems;
   package HC   renames CuBit.Handles.Control;
   package IPC  renames CuBit.Handles.IPC;
   package KA   renames CuBit.Kernel_ABI;
   package KC   renames CuBit.Kernel_Calls;
   package LE   renames CuBit.Launch_Envelopes;
   package M    renames CuBit.Messages;
   package ST   renames CuBit.Startup_Tables;

   use type DA.Outcome;
   use type DI.Domain_Identity;
   use type FPP.Pick_Flags;
   use type FS.File_Handle;
   use type FS.Open_Options;
   use type M.Call_Ending;
   use type M.Process_ID;

   Roots : constant CuBit.Handles.Boot_Roots.Launcher_Handles :=
     CuBit.Handles.Boot_Roots.Process_Manager;
   Passed : Boolean := True;

   Cmd_Ping           : constant Unsigned_32 := 16#6201#;
   Cmd_Store_Endpoint : constant Unsigned_32 := 16#6202#;
   Cmd_FS_Open        : constant Unsigned_32 := 16#6203#;
   Cmd_Pick_Open      : constant Unsigned_32 := 16#6204#;
   Cmd_Forge_Select   : constant Unsigned_32 := 16#6205#;

   Picker_Cmd_Bind    : constant Unsigned_32 := 16#D30E#;
   REPLY_OK           : constant Unsigned_32 := 16#F000#;

   Read_Write_No_Grant : constant Rights :=
     (Read | Write => True, others => False);

   procedure Say (Text : String) is
      Answer : CuBit.Handles.Test_Consoles.Outcome;
      pragma Unreferenced (Answer);
   begin
      Answer := CuBit.Handles.Test_Consoles.Write
        (Roots.Test_Console_Object, "domain-slice4: " & Text & ASCII.LF);
   end Say;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      Say (Name & (if Condition then " PASS" else " FAIL"));
      Passed := Passed and then Condition;
   end Check;

   procedure Idle with No_Return is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Waits.Sleep_For (1_000);
      end loop;
   end Idle;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   IO_Buf    : CuBit.Memory_Loans.Buffer;
   IO_Buf_OK : Boolean := False;

   Max_Image_Bytes : constant := 1024 * 1024;
   Worker_Storage  : Storage_Array (1 .. Max_Image_Bytes) := [others => 0]
     with Alignment => 4096;
   Worker_Size     : Unsigned_64 := 0;
   Picker_Storage  : Storage_Array (1 .. Max_Image_Bytes) := [others => 0]
     with Alignment => 4096;
   Picker_Size     : Unsigned_64 := 0;

   function Load_ELF
     (Path         : String;
      Dest_Storage : in out Storage_Array;
      Out_Size     : out Unsigned_64) return Boolean
   is
      Path_Buf  : CuBit.Memory_Loans.Buffer;
      Win_Buf   : CuBit.Memory_Loans.Buffer;
      OK        : Boolean;
      Msg       : M.Message;
      Tag       : M.MessageTag;
      Handle    : FS.File_Handle := 0;
      File_Size : Unsigned_64 := 0;
      Offset    : Unsigned_64 := 0;
      Chunk_Max : constant Unsigned_64 := 256 * 4096;
   begin
      Out_Size := 0;
      CuBit.Memory_Loans.Create_Mapped (1, Path_Buf, OK);
      if not OK then
         return False;
      end if;
      CuBit.Memory_Loans.Create_Mapped (256, Win_Buf, OK);
      if not OK then
         return False;
      end if;

      declare
         Bytes : String (1 .. Path'Length) with Import, Address => Path_Buf.Base;
      begin
         Bytes := Path;
      end;

      for Attempt in 1 .. 40 loop
         Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (Path'Length));
         Tag := CuBit.Memory_Loans.Call_Lending
           (Roots.Filesystem, Msg, Path_Buf, Writable => False,
            Deadline => Deadline_Ms (5_000));
         if Tag.label = FS.REPLY_OK then
            Handle := FS.File_Handle (Msg.words (0));
            File_Size := Msg.words (1);
            exit;
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (100);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;

      if Handle = 0 or else File_Size = 0 or else File_Size > Max_Image_Bytes then
         return False;
      end if;

      while Offset < File_Size loop
         declare
            Want : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, File_Size - Offset);
            Got  : Unsigned_64;
         begin
            Msg := FS.Read_At_Request (Handle, count => Want, offset => Offset);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, Win_Buf, Writable => True,
               Deadline => Deadline_Ms (5_000));
            if Tag.label /= FS.REPLY_OK then
               return False;
            end if;
            Got := Msg.words (0);
            if Got = 0 or else Offset + Got > File_Size then
               return False;
            end if;
            declare
               Src : Storage_Array (1 .. Storage_Offset (Got))
                 with Import, Address => Win_Buf.Base;
            begin
               Dest_Storage
                 (Storage_Offset (Offset) + 1 .. Storage_Offset (Offset + Got)) := Src;
            end;
            Offset := Offset + Got;
         end;
      end loop;

      Msg := FS.Close_Request (Handle);
      Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (2_000));
      Out_Size := File_Size;
      return True;
   end Load_ELF;

   procedure Write_Buf_String (Text : String; Offset : Storage_Offset := 0) is
      Dst : String (1 .. Text'Length) with Import, Address => IO_Buf.Base + Offset;
   begin
      Dst := Text;
   end Write_Buf_String;

   function Read_Buf_String (Len : Natural; Offset : Storage_Offset := 0) return String is
      Src : String (1 .. Len) with Import, Address => IO_Buf.Base + Offset;
   begin
      return Src;
   end Read_Buf_String;

   procedure FS_Mkdir (Path : String) is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      pragma Unreferenced (Tag);
   begin
      Write_Buf_String (Path);
      Msg.tag := (label => FS.OP_MKDIR, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
   end FS_Mkdir;

   function FS_Seed_File_With_Content (Path, Content : String) return Boolean is
      Msg    : M.Message := FS.Open_Request
        (FS.Nonempty_Path_Byte_Count (Path'Length),
         options => FS.OPEN_CREATE or FS.OPEN_READ_WRITE);
      Tag    : M.MessageTag;
      Handle : FS.File_Handle := 0;
      W_OK   : Boolean := False;
   begin
      Write_Buf_String (Path);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
         return False;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      if Handle = 0 then
         return False;
      end if;
      Write_Buf_String (Content);
      Msg := FS.Write_At_Request (Handle, count => Unsigned_64 (Content'Length), offset => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      W_OK := (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK
               and then Msg.words (0) = Unsigned_64 (Content'Length));
      declare
         Cls      : M.Message := FS.Close_Request (Handle);
         Ignore_T : M.MessageTag;
         pragma Unreferenced (Ignore_T);
      begin
         Ignore_T := IPC.Call (Roots.Filesystem, Cls, Deadline_Ms (2_000));
      end;
      return W_OK;
   end FS_Seed_File_With_Content;

   function FS_Grant_Wildcard_ACL (Pid : M.Process_ID) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => FS.OP_SET_ACL, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => CuBit.Process_IDs.To_Word (Pid), 1 => 0, 2 => 0, 3 => 0];
      Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK;
   end FS_Grant_Wildcard_ACL;

   function FS_Set_Domain_Ceiling
     (Dom_Id : DI.Domain_Identity;
      Prefix : String;
      Flags  : Unsigned_8) return Boolean
   is
      Entry_Size : constant Storage_Offset := 260;
      Msg        : M.Message := M.NULL_MESSAGE;
      Tag        : M.MessageTag;
   begin
      if Prefix'Length = 0 then
         Msg.tag := (label => DCA.Op_Set_Domain_Ceiling, length => 2,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0 => DI.To_Word (Dom_Id), 1 => 0, 2 => 0, 3 => 0];
         Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (3_000));
      else
         declare
            Wire : Storage_Array (1 .. FA.Wire_Entry_Bytes)
              with Import, Address => IO_Buf.Base;
         begin
            Wire := [others => 0];
            Wire (1) := Storage_Element (Flags);
            Wire (2) := Storage_Element (Unsigned_16 (Prefix'Length) and 16#FF#);
            Wire (3) := Storage_Element (Shift_Right (Unsigned_16 (Prefix'Length), 8) and 16#FF#);
            for I in 0 .. Prefix'Length - 1 loop
               Wire (Storage_Offset (FA.Wire_Header_Bytes + 1 + I)) :=
                 Storage_Element (Character'Pos (Prefix (Prefix'First + I)));
            end loop;
         end;
         Msg.tag := (label => DCA.Op_Set_Domain_Ceiling, length => 2,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0 => DI.To_Word (Dom_Id), 1 => 1, 2 => 0, 3 => 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      end if;
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end FS_Set_Domain_Ceiling;

   type Worker_Handle is record
      Child : HC.Spawned_Child;
      Ready : Boolean := False;
   end record;

   function Spawn_Process
     (Image      : System.Address;
      Image_Size : Unsigned_64;
      Name       : String;
      Dom_Id     : DI.Domain_Identity;
      Out_Proc   : out Worker_Handle) return Boolean
   is
      SR        : constant HC.Spawn_Result :=
        HC.Spawn (Roots.Process_Root, Image, Image_Size, Name,
                  CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      T         : ST.Table := ST.Empty_Table;
      Table_Buf : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Table_Len : ST.Table_Length := 0;
      Fits      : Boolean := False;
      Block     : LE.Block (1 .. LE.Maximum_Overhead + 64) := [others => 0];
      Block_Len : LE.Block_Length := 0;
      Env_Mem   : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK    : Boolean := False;
      No_Words  : HC.Bootstrap_Words (1 .. 0) := [];
      Deliv_OK  : Boolean := False;
   begin
      Out_Proc.Ready := False;
      if not SR.Spawned then
         return False;
      end if;
      Out_Proc.Child := SR.Value;
      if Dom_Id /= DI.No_Domain and then Dom_Id /= DI.System_Domain then
         if Dom.Bind_Process (Roots.Domain_Authority, Out_Proc.Child.Control, Dom_Id) /= DA.Done then
            return False;
         end if;
         if Dom.Create_Bridge (Roots.Domain_Authority, Out_Proc.Child.Mailbox, DI.System_Domain) /= DA.Done then
            return False;
         end if;
      end if;

      T.Count := 3;
      T.Entries (1) :=
        (Label => ST.To_Name (ST.Self_Text), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Out_Proc.Child.Child_Self));
      T.Entries (2) :=
        (Label => ST.To_Name (ST.Self_Process_Text), Kind => ST.Process,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Out_Proc.Child.Child_Self_Process));
      T.Entries (3) :=
        (Label => ST.To_Name (ST.Self_Recv_Text), Kind => ST.Endpoint_Recv,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Out_Proc.Child.Child_Self_Recv));

      ST.Encode (T, Table_Buf, Table_Len);
      LE.Append (Block, Block_Len, Table_Buf (1 .. Table_Len), Fits);
      if not Fits then
         return False;
      end if;

      HC.Make_Envelope_Memory (Block'Address, Unsigned_64 (Block_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         return False;
      end if;

      if not HC.Resume (Out_Proc.Child.Child, Out_Proc.Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         return False;
      end if;

      Deliv_OK := HC.Deliver_Bootstrap
        (Target          => Out_Proc.Child.Mailbox,
         Words           => No_Words,
         Count           => 0,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Block_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
      if not Deliv_OK then
         return False;
      end if;

      Out_Proc.Ready := True;
      return True;
   end Spawn_Process;

   function Give_Endpoint
     (Target : Endpoint;
      Cmd    : Unsigned_32;
      Slot   : Unsigned_64;
      Ep     : Endpoint) return Boolean
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Res : IPC.Call_Result;
   begin
      Msg.tag := (label => Cmd, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Slot, 1 => 0, 2 => 0, 3 => 0];
      Res := IPC.Call_With
        (Target   => Target,
         Msg      => Msg,
         Deadline => Deadline_Ms (3_000),
         Handles  => [1 => IPC.Copied (Copy (Ep, Read_Write_No_Grant))],
         Capacity => 0);
      return Res.Answered and then
        (Res.Tag.label = REPLY_OK or else Res.Tag.label = DCA.Reply_Broker_OK);
   end Give_Endpoint;

   function Worker_Ping (W : Worker_Handle; N : Unsigned_64) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => Cmd_Ping, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => N, 1 => 0, 2 => 0, 3 => 0];
      Tag := IPC.Call (W.Child.Mailbox, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered
        and then Tag.label = REPLY_OK
        and then Msg.words (0) = N + 1;
   end Worker_Ping;

   function Worker_FS_Open (W : Worker_Handle; Path : String) return Unsigned_32 is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Path);
      Msg.tag := (label => Cmd_FS_Open, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Path'Length), 1 => 0, 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Child.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
         return Unsigned_32 (Msg.words (0));
      end if;
      return 0;
   end Worker_FS_Open;

   function Picker_Set_Selection
     (Picker         : Endpoint;
      Source_Domain  : DI.Domain_Identity;
      Path           : String;
      Confirmed      : Boolean;
      Guard_Approved : Boolean;
      Source_Frozen  : Boolean;
      Dest_Frozen    : Boolean;
      Source_Rank    : Unsigned_8;
      Dest_Rank      : Unsigned_8) return Boolean
   is
      Flags : constant Unsigned_64 :=
        (if Confirmed then Unsigned_64 (1) else 0)
        or (if Guard_Approved then Unsigned_64 (2) else 0)
        or (if Source_Frozen then Unsigned_64 (4) else 0)
        or (if Dest_Frozen then Unsigned_64 (8) else 0);
      Ranks : constant Unsigned_64 :=
        Unsigned_64 (Source_Rank) or Shift_Left (Unsigned_64 (Dest_Rank), 8);
      Msg   : M.Message := M.NULL_MESSAGE;
      Tag   : M.MessageTag;
   begin
      Write_Buf_String (Path);
      Msg.tag := (label => FPP.Op_Pick_Headless_Select, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => DI.To_Word (Source_Domain), 1 => Unsigned_64 (Path'Length),
                    2 => Flags, 3 => Ranks];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Picker, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end Picker_Set_Selection;

   procedure Worker_Pick_Open
     (W         : Worker_Handle;
      Flags     : FPP.Pick_Flags;
      Reply_Lab : out Unsigned_32;
      Word1     : out Unsigned_64;
      Word2     : out Unsigned_64)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Lab := 0;
      Word1 := 0;
      Word2 := 0;
      Msg.tag := (label => Cmd_Pick_Open, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Flags), 1 => 0, 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Child.Mailbox, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (4_000));
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
         Reply_Lab := Unsigned_32 (Msg.words (0));
         Word1 := Msg.words (1);
         Word2 := Msg.words (2);
      end if;
   end Worker_Pick_Open;

   --  Query kernel Domain_ABI.Stats_Label directly on a RO derived handle of
   --  Roots.Domain_Authority via CuBit.Kernel_Calls.
   Stats_Dom_Word : Unsigned_64 := 0;

   procedure Query_Kernel_Domain_Stats
     (Scrubs      : out Unsigned_64;
      L1Ds        : out Unsigned_64;
      Caps_Packed : out Unsigned_64;
      OK          : out Boolean)
   is
      Msg    : M.Message := M.NULL_MESSAGE;
      Status : Unsigned_64;
   begin
      Scrubs := 0;
      L1Ds := 0;
      Caps_Packed := 0;
      OK := False;
      if Stats_Dom_Word = 0 then
         declare
            Der : constant HC.Derive_Result :=
              HC.Derive_Handle (Copy (Roots.Domain_Authority, Read_Only));
         begin
            if not Der.Derived then
               return;
            end if;
            Stats_Dom_Word := Der.Word;
         end;
      end if;
      Msg.tag := (label => DA.Stats_Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Status := KC.Call (KA.Call_Endpoint, Stats_Dom_Word,
                         Unsigned_64 (To_Integer (Msg'Address)), 0, M.Wait_Forever);
      if Status /= 0 and then Status /= Unsigned_64'Last
        and then Msg.words (0) = DA.Outcome_Word (DA.Done)
      then
         Scrubs := Msg.words (1);
         L1Ds := Msg.words (2);
         Caps_Packed := Msg.words (3);
         OK := True;
      end if;
   end Query_Kernel_Domain_Stats;

   D_Work     : DI.Domain_Identity := DI.No_Domain;
   D_Personal : DI.Domain_Identity := DI.No_Domain;
   D_Web      : DI.Domain_Identity := DI.No_Domain;
   D_Vault    : DI.Domain_Identity := DI.No_Domain;

   Picker     : Worker_Handle;
   W_Work     : Worker_Handle;
   W_Personal : Worker_Handle;
   W_Web      : Worker_Handle;
   W_Vault    : Worker_Handle;

   Work_File    : constant String := "@nvme:0/domains/work/proposal.txt";
   Work_Payload : constant String := "Q4-BUDGET-CONFIDENTIAL-42";
   Vault_File   : constant String := "@nvme:0/domains/vault/seed.txt";
   Vault_Payload : constant String := "VAULT-MNEMONIC-99";

   R_Lab : Unsigned_32;
   R_W1  : Unsigned_64;
   R_W2  : Unsigned_64;

   Scrub_0, L1D_0, Caps_0 : Unsigned_64;
   Scrub_1, L1D_1, Caps_1 : Unsigned_64;
   Stats_OK_0, Stats_OK_1 : Boolean;
begin
   HC.Use_Self_Process (Roots.Self_Process);
   IPC.Use_Own_Endpoint (Roots.Self_Recv);
   IPC.Accept_Handles (4);

   --  Register as DRIVER_PROCMGR so filesystem.svc authenticates our admin
   --  ACL/ceiling calls, and signal devmgr OP_READY so bootstrap completes.
   declare
      Ignore_Reg : constant Unsigned_64 :=
        M.registerDriver (M.DRIVER_PROCMGR, Roots.Registration);
      pragma Unreferenced (Ignore_Reg);
      OP_READY   : constant Unsigned_32 := 16#FF00#;
      Ready_Msg  : M.Message := M.NULL_MESSAGE;
      Ignore_Tag : M.MessageTag;
      pragma Unreferenced (Ignore_Tag);
   begin
      Ready_Msg.tag := (label => OP_READY, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Ignore_Tag := M.capSend (Roots.Ready, Ready_Msg, M.Wait_Forever);
   end;

   Say ("starting Trust Domain Slice 4 live KVM probe (file-picker + Shielded switch)");
   CuBit.Memory_Loans.Create_Mapped (2, IO_Buf, IO_Buf_OK);
   Check (IO_Buf_OK, "Allocate IO_Buf");
   Check (Valid (Roots.Domain_Authority) and then Valid (Roots.Filesystem),
          "Boot roots (Domain_Authority, Filesystem)");

   --  1. Load file-picker.app and domain-slice4-worker.app from NVMe.
   Check (Load_ELF ("@nvme:0/file-picker.app", Picker_Storage, Picker_Size),
          "Load file-picker.app ELF");
   Check (Load_ELF ("@nvme:0/domain-slice4-worker.app", Worker_Storage, Worker_Size),
          "Load domain-slice4-worker.app ELF");

   --  2. Mark Filesystem as kernel Broker_Endpoint and seed NVMe domain files.
   Check (Dom.Mark_Broker (Roots.Domain_Authority, Roots.Filesystem) = DA.Done,
          "Mark filesystem.svc as Broker_Endpoint");
   FS_Mkdir ("@nvme:0/domains");
   FS_Mkdir ("@nvme:0/domains/work");
   FS_Mkdir ("@nvme:0/domains/personal");
   FS_Mkdir ("@nvme:0/domains/web");
   FS_Mkdir ("@nvme:0/domains/vault");
   Check (FS_Seed_File_With_Content (Work_File, Work_Payload),
          "Seed @nvme:0/domains/work/proposal.txt with confidential payload");
   Check (FS_Seed_File_With_Content (Vault_File, Vault_Payload),
          "Seed @nvme:0/domains/vault/seed.txt with vault payload");

   --  3. Create Work (unshielded), Personal (unshielded), Web (Shielded), Vault (Shielded).
   declare
      C1 : constant Dom.Create_Result := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => False);
      C2 : constant Dom.Create_Result := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => False);
      C3 : constant Dom.Create_Result := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => True);
      C4 : constant Dom.Create_Result := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => True);
   begin
      D_Work := C1.Domain;
      D_Personal := C2.Domain;
      D_Web := C3.Domain;
      D_Vault := C4.Domain;
      Check (C1.Outcome = DA.Done and then C2.Outcome = DA.Done
             and then C3.Outcome = DA.Done and then C4.Outcome = DA.Done,
             "Create Work, Personal, Web(Shielded), Vault(Shielded) domains");
   end;

   --  Install strict FS Domain_Ceilings.
   Check (FS_Set_Domain_Ceiling (D_Work, "@nvme:0/domains/work", 11)
          and then FS_Set_Domain_Ceiling (D_Personal, "@nvme:0/domains/personal", 11)
          and then FS_Set_Domain_Ceiling (D_Web, "@nvme:0/domains/web", 11)
          and then FS_Set_Domain_Ceiling (D_Vault, "@nvme:0/domains/vault", 11),
          "Install per-domain FS ceilings on filesystem.svc");

   --  4. Spawn file-picker.app in System_Domain, mark as Broker_Endpoint, wire FS.
   Check (Spawn_Process (Picker_Storage'Address, Picker_Size, "file-picker", DI.System_Domain, Picker),
          "Spawn file-picker.app in System_Domain");
   Check (Dom.Mark_Broker (Roots.Domain_Authority, Picker.Child.Mailbox) = DA.Done,
          "Mark file-picker.app mailbox as kernel Broker_Endpoint");
   Check (FS_Grant_Wildcard_ACL (Picker.Child.Child)
          and then Give_Endpoint (Picker.Child.Mailbox, Picker_Cmd_Bind, 1, Roots.Filesystem),
          "Bind filesystem.svc to System-domain file-picker.app");

   --  5. Spawn workers in Work, Personal, Web(Shielded), Vault(Shielded).
   Check (Spawn_Process (Worker_Storage'Address, Worker_Size, "s4-work", D_Work, W_Work)
          and then Spawn_Process (Worker_Storage'Address, Worker_Size, "s4-pers", D_Personal, W_Personal)
          and then Spawn_Process (Worker_Storage'Address, Worker_Size, "s4-web", D_Web, W_Web)
          and then Spawn_Process (Worker_Storage'Address, Worker_Size, "s4-vault", D_Vault, W_Vault),
          "Spawn workers in Work, Personal, Web(Shielded), Vault(Shielded)");

   --  Give workers intentionally OVERLY-BROAD wildcard FS ACLs + file-picker endpoint.
   Check (FS_Grant_Wildcard_ACL (W_Work.Child.Child)
          and then FS_Grant_Wildcard_ACL (W_Personal.Child.Child)
          and then FS_Grant_Wildcard_ACL (W_Web.Child.Child)
          and then FS_Grant_Wildcard_ACL (W_Vault.Child.Child)
          and then Give_Endpoint (W_Work.Child.Mailbox, Cmd_Store_Endpoint, 1, Roots.Filesystem)
          and then Give_Endpoint (W_Personal.Child.Mailbox, Cmd_Store_Endpoint, 1, Roots.Filesystem)
          and then Give_Endpoint (W_Web.Child.Mailbox, Cmd_Store_Endpoint, 1, Roots.Filesystem)
          and then Give_Endpoint (W_Vault.Child.Mailbox, Cmd_Store_Endpoint, 1, Roots.Filesystem)
          and then Give_Endpoint (W_Work.Child.Mailbox, Cmd_Store_Endpoint, 2, Picker.Child.Mailbox)
          and then Give_Endpoint (W_Personal.Child.Mailbox, Cmd_Store_Endpoint, 2, Picker.Child.Mailbox)
          and then Give_Endpoint (W_Web.Child.Mailbox, Cmd_Store_Endpoint, 2, Picker.Child.Mailbox)
          and then Give_Endpoint (W_Vault.Child.Mailbox, Cmd_Store_Endpoint, 2, Picker.Child.Mailbox)
          and then Give_Endpoint (W_Web.Child.Mailbox, Cmd_Store_Endpoint, 3, Picker.Child.Mailbox),
          "Wire wildcard FS + Broker File Picker endpoints to all workers");

   --  =======================================================================
   --  SECTION A: Broker File Picker ("Powerbox") live enforcement
   --  =======================================================================

   --  A1. Direct confinement baseline: Web CANNOT open Work's file directly.
   Check (Worker_FS_Open (W_Web, Work_File) /= FS.REPLY_OK,
          "Picker: Web REFUSED direct FS open of Work file despite wildcard process ACL");

   --  A2. High -> Low (Work Rank 1 -> Web Rank 0) WITHOUT Guard -> DENIED.
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => False,
                                Source_Frozen => False, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 0),
          "Picker: stage Work->Web High->Low selection without Guard");
   Worker_Pick_Open (W_Web, FPP.Pick_Request_Write, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Denied,
          "Picker: Work(Rank 1) -> Web(Rank 0) without Guard REFUSED (Reply_Pick_Denied)");

   --  A3. High -> Low (Work Rank 1 -> Web Rank 0) WITH Guard -> RO Snapshot!
   --      Even though Web asked for Pick_Request_Write, it receives an immutable
   --      Read-Only, non-regrantable CAP_MEMORY snapshot containing exact bytes!
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => True,
                                Source_Frozen => False, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 0),
          "Picker: stage Work->Web selection with Guard approval");
   Worker_Pick_Open (W_Web, FPP.Pick_Request_Write, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Snapshot
          and then R_W1 = Unsigned_64 (Work_Payload'Length)
          and then Read_Buf_String (Work_Payload'Length) = Work_Payload,
          "Picker: Work->Web returns exact file bytes via CAP_MEMORY snapshot");
   Check ((R_W2 and 1) /= 0,
          "Picker: Web mapped snapshot Read-Only");
   Check ((R_W2 and 2) /= 0,
          "Picker: kernel REFUSED Writable map of cross-domain snapshot");
   Check ((R_W2 and 4) /= 0,
          "Picker: kernel REFUSED re-granting cross-domain snapshot (no RIGHT_GRANT)");
   Check (Worker_FS_Open (W_Web, Work_File) /= FS.REPLY_OK,
          "Picker: Web STILL refused direct FS open of Work file after snapshot pick");

   --  A4. Peer-rank cross-domain (Work Rank 1 -> Personal Rank 1) without Guard.
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => False,
                                Source_Frozen => False, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 1),
          "Picker: stage peer-rank Work->Personal selection without Guard");
   Worker_Pick_Open (W_Personal, FPP.Pick_Read_Only, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Snapshot
          and then R_W1 = Unsigned_64 (Work_Payload'Length)
          and then Read_Buf_String (Work_Payload'Length) = Work_Payload
          and then (R_W2 and 3) = 3,
          "Picker: Work->Personal peer-rank pick delivers immutable RO snapshot");

   --  A5. Same-domain pick (Work -> Work with Write) returns RW path!
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => False,
                                Source_Frozen => False, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 1),
          "Picker: stage same-domain Work->Work selection");
   Worker_Pick_Open (W_Work, FPP.Pick_Request_Write, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Path
          and then R_W1 = Unsigned_64 (Work_File'Length)
          and then R_W2 = 1
          and then Read_Buf_String (Work_File'Length) = Work_File,
          "Picker: same-domain Work->Work pick returns Reply_Pick_Path with RW=1");

   --  A6. Unconfirmed pick -> Reply_Pick_Cancelled.
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => False, Guard_Approved => True,
                                Source_Frozen => False, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 0),
          "Picker: stage unconfirmed selection");
   Worker_Pick_Open (W_Web, FPP.Pick_Read_Only, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Cancelled,
          "Picker: unconfirmed selection returns Reply_Pick_Cancelled");

   --  A7. Frozen source & frozen dest -> Reply_Pick_Denied.
   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => True,
                                Source_Frozen => True, Dest_Frozen => False,
                                Source_Rank => 1, Dest_Rank => 0),
          "Picker: stage frozen-source selection");
   Worker_Pick_Open (W_Web, FPP.Pick_Read_Only, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Denied,
          "Picker: frozen source domain returns Reply_Pick_Denied");

   Check (Picker_Set_Selection (Picker.Child.Mailbox, D_Work, Work_File,
                                Confirmed => True, Guard_Approved => True,
                                Source_Frozen => False, Dest_Frozen => True,
                                Source_Rank => 1, Dest_Rank => 0),
          "Picker: stage frozen-dest selection");
   Worker_Pick_Open (W_Web, FPP.Pick_Read_Only, R_Lab, R_W1, R_W2);
   Check (R_Lab = FPP.Reply_Pick_Denied,
          "Picker: frozen dest domain returns Reply_Pick_Denied");

   --  A8. Non-System caller forgery of Op_Pick_Headless_Select -> DENIED!
   declare
      F_Msg : M.Message := M.NULL_MESSAGE;
      F_Tag : M.MessageTag;
   begin
      F_Msg.tag := (label => Cmd_Forge_Select, length => 1, protocol => 0, ipc => <>, reserved => 0);
      F_Msg.words := [0 => DI.To_Word (D_Vault), 1 => 0, 2 => 0, 3 => 0];
      F_Tag := IPC.Call (W_Web.Child.Mailbox, F_Msg, Deadline_Ms (3_000));
      Check (M.Ending_Of (F_Tag) = M.Call_Answered
             and then F_Tag.label = REPLY_OK
             and then Unsigned_32 (F_Msg.words (0)) = DCA.Reply_Broker_Denied,
             "Picker: non-System Web worker REFUSED Op_Pick_Headless_Select forgery");
   end;

   --  =======================================================================
   --  SECTION B: Kernel Shielded Switch_Controller & Microarchitectural Scrub
   --  =======================================================================
   Query_Kernel_Domain_Stats (Scrub_0, L1D_0, Caps_0, Stats_OK_0);
   Check (Stats_OK_0, "Kernel: Domain_ABI.Stats_Label baseline query");

   declare
      All_Pings_OK : Boolean := True;
   begin
      for Round in Unsigned_64 range 1 .. 40 loop
         All_Pings_OK := All_Pings_OK
           and then Worker_Ping (W_Work, Round * 10 + 1)
           and then Worker_Ping (W_Web, Round * 10 + 2)
           and then Worker_Ping (W_Vault, Round * 10 + 3)
           and then Worker_Ping (W_Personal, Round * 10 + 4);
      end loop;
      Check (All_Pings_OK,
             "Kernel: 40 rounds alternating Work/Web(Shielded)/Vault(Shielded)/Personal switches");
   end;

   Query_Kernel_Domain_Stats (Scrub_1, L1D_1, Caps_1, Stats_OK_1);
   Say ("Kernel stats: scrubs=" & Unsigned_64'Image (Scrub_0) & " ->" & Unsigned_64'Image (Scrub_1)
        & " l1d=" & Unsigned_64'Image (L1D_0) & " ->" & Unsigned_64'Image (L1D_1)
        & " ibpb=" & Boolean'Image ((Caps_1 and 1) /= 0)
        & " md_clear=" & Boolean'Image ((Caps_1 and 2) /= 0)
        & " l1d_cap=" & Boolean'Image ((Caps_1 and 4) /= 0)
        & " smt_pairs=" & Unsigned_64'Image (Shift_Right (Caps_1, 8) and 16#FF#)
        & " smt_defers=" & Unsigned_64'Image (Shift_Right (Caps_1, 32)));
   Check (Stats_OK_1 and then Scrub_1 > Scrub_0,
          "Kernel: Shielded Switch_Controller executed microarch scrubs (Scrub_1 > Scrub_0)");
   Check (Stats_OK_1 and then L1D_1 > L1D_0,
          "Kernel: Shielded Switch_Controller executed L1D flushes on Shielded exit (L1D_1 > L1D_0)");

   Check (Passed, "done");
   Idle;
end Main;
