------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and consistency invariants for self-replacing root
--  managers procmgr.svc and devmgr.svc (HOTSWAP-001.6).
--
--  @description
--  Encodes and validates pointer-free supervisor/device-manager state inside a
--  Service_Handoff_ABI ("CBSHND01") FIPS 180-4 SHA-384-sealed capsule:
--    - Sec_Procmgr_Meta      : active generation, plan entry count, live
--                              process count, role count, replacement policy
--    - Sec_Procmgr_Processes : supervised process records (PID, Trust Domain,
--                              startup plan index, flags, manifest identity)
--    - Sec_Procmgr_Roles     : registered service role -> PID mappings with
--                              SPARK-proved Procmgr_State_Consistent (no
--                              duplicate PIDs or roles; every role binds to
--                              a valid non-zero PID)
--    - Sec_Devmgr_Bindings   : PCI/platform device-to-driver instance bindings
--                              (PCI BDF, ordinal, driver PID, interrupt mode,
--                              driver name) with SPARK-proved
--                              Devmgr_Bindings_Consistent
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package Root_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   Sec_Procmgr_Meta      : constant Unsigned_32 := 16#0601#;
   Sec_Procmgr_Processes : constant Unsigned_32 := 16#0602#;
   Sec_Procmgr_Roles     : constant Unsigned_32 := 16#0603#;
   Sec_Devmgr_Bindings   : constant Unsigned_32 := 16#0604#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   Max_Processes      : constant := 256;
   Max_Roles          : constant := 64;
   Max_Bindings       : constant := 64;
   Max_Identity_Bytes : constant := 64;
   Max_Driver_Name    : constant := 32;

   Procmgr_Meta_Bytes    : constant := 48;
   Process_Record_Bytes  : constant := 96;
   Role_Record_Bytes     : constant := 16;
   Binding_Record_Bytes  : constant := 64;

   Policy_Flag_Allow_App_Replace : constant Unsigned_32 := 16#0001#;
   Policy_Flag_Secure_Boot_On    : constant Unsigned_32 := 16#0002#;

   type Procmgr_Meta is record
      Active_Generation : Unsigned_64 := 0;
      Process_Count     : Unsigned_32 := 0;
      Role_Count        : Unsigned_32 := 0;
      Plan_Entry_Count  : Unsigned_32 := 0;
      Policy_Flags      : Unsigned_32 := 0;
      Domain_Count      : Unsigned_32 := 0;
      Uptime_Ms         : Unsigned_64 := 0;
   end record;

   type Process_Record is record
      PID             : Unsigned_64 := 0;
      Domain_Id       : Unsigned_64 := 0;
      Plan_Index      : Unsigned_32 := 0;
      Flags           : Unsigned_32 := 0;
      Identity_Length : Natural range 0 .. Max_Identity_Bytes := 0;
      Identity        : String (1 .. Max_Identity_Bytes) := [others => ' '];
   end record;

   type Role_Record is record
      Role_Id : Unsigned_32 := 0;
      Flags   : Unsigned_32 := 0;
      PID     : Unsigned_64 := 0;
   end record;

   type Device_Binding_Record is record
      PCI_Bus        : Unsigned_8  := 0;
      PCI_Slot       : Unsigned_8  := 0;
      PCI_Func       : Unsigned_8  := 0;
      Interrupt_Mode : Unsigned_8  := 0;  --  0=Polled, 1=MSI, 2=MSIX
      Ordinal        : Unsigned_16 := 0;
      Flags          : Unsigned_16 := 0;
      Driver_PID     : Unsigned_64 := 0;
      BAR0_Phys      : Unsigned_64 := 0;
      Name_Length    : Natural range 0 .. Max_Driver_Name := 0;
      Driver_Name    : String (1 .. Max_Driver_Name) := [others => ' '];
   end record;

   type Process_Array is array (Natural range <>) of Process_Record;
   type Role_Array is array (Natural range <>) of Role_Record;
   type Binding_Array is array (Natural range <>) of Device_Binding_Record;

   procedure Encode_Procmgr_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Procmgr_Meta)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Procmgr_Meta_Bytes - 1;

   procedure Decode_Procmgr_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Procmgr_Meta;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Procmgr_Meta_Bytes - 1,
          Post => (if OK then
                     Meta.Process_Count <= Max_Processes
                     and then Meta.Role_Count <= Max_Roles);

   procedure Encode_Process_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Process_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Process_Record_Bytes - 1;

   procedure Decode_Process_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Process_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Process_Record_Bytes - 1,
          Post => (if OK then Item.PID /= 0 and then Item.Identity_Length in 1 .. Max_Identity_Bytes);

   procedure Encode_Role_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Role_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Role_Record_Bytes - 1;

   procedure Decode_Role_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Role_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Role_Record_Bytes - 1,
          Post => (if OK then Item.Role_Id /= 0 and then Item.PID /= 0);

   procedure Encode_Device_Binding
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Device_Binding_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Binding_Record_Bytes - 1;

   procedure Decode_Device_Binding
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Device_Binding_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Binding_Record_Bytes - 1,
          Post => (if OK then
                     Item.PCI_Slot <= 31
                     and then Item.PCI_Func <= 7
                     and then Item.Interrupt_Mode <= 2
                     and then Item.Name_Length in 1 .. Max_Driver_Name);

   --  Proves no duplicate PIDs, no duplicate Role_Ids, valid non-zero entries.
   function Procmgr_State_Consistent
     (Meta  : Procmgr_Meta;
      Procs : Process_Array;
      Roles : Role_Array) return Boolean
     with Pre  => Procs'Length <= Max_Processes and then Roles'Length <= Max_Roles,
          Post => Procmgr_State_Consistent'Result =
            (Meta.Process_Count = Unsigned_32 (Procs'Length)
             and then Meta.Role_Count = Unsigned_32 (Roles'Length)
             and then (for all I in Procs'Range =>
                         Procs (I).PID /= 0
                         and then Procs (I).Identity_Length in 1 .. Max_Identity_Bytes
                         and then (for all J in Procs'Range =>
                                     (if I /= J then Procs (I).PID /= Procs (J).PID)))
             and then (for all A in Roles'Range =>
                         Roles (A).Role_Id /= 0
                         and then Roles (A).PID /= 0
                         and then (for all B in Roles'Range =>
                                     (if A /= B then Roles (A).Role_Id /= Roles (B).Role_Id))));

   --  Proves no two active device bindings claim the same PCI (Bus, Slot, Func).
   function Devmgr_Bindings_Consistent (Items : Binding_Array) return Boolean
     with Pre  => Items'Length <= Max_Bindings,
          Post => Devmgr_Bindings_Consistent'Result =
            (for all I in Items'Range =>
               Items (I).PCI_Slot <= 31
               and then Items (I).PCI_Func <= 7
               and then Items (I).Interrupt_Mode <= 2
               and then Items (I).Name_Length in 1 .. Max_Driver_Name
               and then (for all J in Items'Range =>
                           (if I /= J then
                              not (Items (I).PCI_Bus = Items (J).PCI_Bus
                                   and then Items (I).PCI_Slot = Items (J).PCI_Slot
                                   and then Items (I).PCI_Func = Items (J).PCI_Func))));

end Root_Handoff_ABI;
