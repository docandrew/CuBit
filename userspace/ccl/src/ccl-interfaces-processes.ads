pragma Ada_2022;
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;
with CCL.Objects.Holders;

--  Running processes and process lifecycle through procmgr:
--  proc.list (procmgr process-observer), proc.spawn, proc.stop,
--  proc.disconnect, and proc.attached. The types are CCL source
--  (TYPE_SOURCE), checked by the CCL type checker when the interface is
--  published. The keys are SHA-256 of TYPE_SOURCE, then "#" and the type's
--  name (tests/ccl-console/check_interface_keys.py checks them).
package CCL.Interfaces.Processes with SPARK_Mode is

   --  What Publish adds to a catalog: one interface and this many data
   --  schemas. CCL_Host_Environment sums these to check the catalog's
   --  capacity at compile time; tests/ccl-install's probe checks a real run.
   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS : constant := 5;
   --  Declared types Publish adds to the catalog's registry (its named
   --  types and the list types it specializes).
   PUBLISHED_TYPES : constant := 8;
   use Standard.Interfaces;

   TYPE_SOURCE : constant String :=
     "(type Run_State (enum Ready Running Sleeping Waiting Waiting_Event Sending Receiving " &
     "Waiting_Reply Waiting_Completion Suspended Futex_Waiting Vm_Halted Unknown)) (type " &
     "Bytes (range 0 " &
     "9223372036854775807)) (type Milliseconds (range 0 9223372036854775807)) (type Process " &
     "(record (pid Integer) (name String) (identity String) (state Run_State) (memory Bytes) " &
     "(launcher Integer) (age Milliseconds))) " &
     "(type Spawn_Process (record (name String) (program String))) " &
     "(type Spawned_Process (record (pid Integer) (name String) (program String) (ports String)))";
   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#1A96_B956_20DC_78F2#,
      16#7CAE_3128_6EFC_8CC2#,
      16#D907_0FCE_3FA2_17F2#,
      16#7B99_5B5E_AFBD_5133#];
   PROCESS_KEY : constant CCL.Objects.Schema_Key :=
     [16#E9E0_EF83_EB0A_0C5B#,
      16#965C_DA93_39ED_43CA#,
      16#F5A2_8D56_E78F_615C#,
      16#1A4B_D7D0_2076_2AEE#];
   PROCESSES_KEY : constant CCL.Objects.Schema_Key :=
     [16#7FB0_BE50_8328_662A#,
      16#3889_20AD_2783_8DBD#,
      16#C4BE_BF6B_3A42_5B04#,
      16#BA9B_2F28_7EA5_6D6E#];
   SPAWN_KEY : constant CCL.Objects.Schema_Key :=
     [16#76DA_54CC_BA5E_3F81#,
      16#1BB1_605C_3C3A_C613#,
      16#EC08_50B9_D614_F734#,
      16#A45A_098A_1B5D_18CF#];
   SPAWNED_KEY : constant CCL.Objects.Schema_Key :=
     [16#03ED_B0E0_4466_43A8#,
      16#266F_0F4F_FC0A_7539#,
      16#9084_9880_EB50_C266#,
      16#E7CA_633F_E3E8_6E47#];
   SPAWNED_LIST_KEY : constant CCL.Objects.Schema_Key :=
     [16#28A1_F42D_45D8_410D#,
      16#39D6_5C84_FF96_4D4D#,
      16#4784_932F_D116_AB5A#,
      16#99DD_DDCD_41E3_BF8D#];

   --  The kernel's states (process.ads ProcessState) after INVALID, in order,
   --  then Unknown: a state this console does not know yet is listed as
   --  Unknown, never dropped (tests/ccl-console/check_run_state.py keeps the
   --  list in step with the kernel's).
   type Run_State is
     (Ready, Running, Sleeping, Waiting, Waiting_Event, Sending, Receiving,
      Waiting_Reply, Waiting_Completion, Suspended, Futex_Waiting, Vm_Halted,
      Unknown);
   subtype Kernel_Run_State is Run_State range Ready .. Vm_Halted;
   PROCESS_FIELDS : constant := 7;
   --  A Process takes its product cell, pid, name, identity, two cells of
   --  state and three Integers; a listing's count cell comes first. The
   --  result image (CCL.Objects.Maximum_Cells) then holds 55 processes:
   --  the named ceiling of one (proc.list) (more running is a refusal
   --  that says so, never a silent prefix).
   PROCESS_CELLS : constant := 1 + 1 + 1 + 1 + 2 + 3;
   MAXIMUM_LISTED : constant := (CCL.Objects.Maximum_Cells - 1) / PROCESS_CELLS;

   MAX_ALIAS   : constant := 64;
   MAX_PROGRAM : constant := 96;
   MAX_PORTS   : constant := 128;

   subtype Alias_Text   is String (1 .. MAX_ALIAS);
   subtype Program_Text is String (1 .. MAX_PROGRAM);
   subtype Ports_Text   is String (1 .. MAX_PORTS);

   type Spawned_Record is record
      Pid         : Integer_64 := 0;
      Name        : Alias_Text := [others => ' '];
      Name_Len    : Natural range 0 .. MAX_ALIAS := 0;
      Program     : Program_Text := [others => ' '];
      Program_Len : Natural range 0 .. MAX_PROGRAM := 0;
      Ports       : Ports_Text := [others => ' '];
      Ports_Len   : Natural range 0 .. MAX_PORTS := 0;
   end record;

   type Spawned_Record_Array is array (Positive range <>) of Spawned_Record;

   type Operation is (List, Spawn, Stop, Disconnect, Attached);
   subtype Lifecycle_Operation is Operation range Spawn .. Attached;

   function Name (Item : Operation) return String is
     (case Item is
         when List       => "list",
         when Spawn      => "spawn",
         when Stop       => "stop",
         when Disconnect => "disconnect",
         when Attached   => "attached");
   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Processes);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));
   function Handles_Lifecycle (Binding : Unsigned_32) return Boolean is
     (Binding in Binding_Of (Lifecycle_Operation'First) .. Binding_Of (Lifecycle_Operation'Last));

   type Contracts is record
      Process, Processes, Spawn, Spawned, Spawned_List : CCL.Objects.Binding;
   end record;
   --  Check TYPE_SOURCE and bind Process, List<Process>, Spawn_Process,
   --  Spawned_Process, and List<Spawned_Process>.
   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   procedure Read_Spawn
     (Contract    : CCL.Objects.Binding;
      Value       : CCL.Objects.Holders.Holder;
      Name        : out Alias_Text;
      Name_Len    : out Natural;
      Program     : out Program_Text;
      Program_Len : out Natural;
      Valid       : out Boolean);

   procedure Spawned_Value
     (Contract : CCL.Objects.Binding;
      Item     : Spawned_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure Spawned_List_Value
     (Contract : CCL.Objects.Binding;
      Items    : Spawned_Record_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);
end CCL.Interfaces.Processes;
