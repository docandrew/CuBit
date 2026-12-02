------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Shared zero-copy block ring types, Submission_Queues instance, and
--  SPARK-verified submission decoder.
--
--  @description
--  The persistent block ring uses CuBit.Request_Channels' producer-owned
--  two-region layout over two persistent CAP_MEMORY objects exchanged once on
--  OP_OPEN_RING:
--    - Client region (client RW, driver hardware RO):
--      page 0 Request_Channels header, page 1 SQ ring, pages 2 .. 1+Data_Pages
--      write data arena.
--    - Server region (driver RW, client hardware RO):
--      page 0 Request_Channels header, page 1 CQ ring, pages 2 .. 1+Data_Pages
--      read data arena.
--
--  Each side writes only its own region and maps its peer's region read-only.
--  Decode_Submission proves that every accepted transfer fits both the device
--  geometry and the mapped data arena without overflow.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Submission_Queues;

package CuBit.Block_Ring_Layout with SPARK_Mode is

   Page_Bytes          : constant := 4096;
   Slot_Bits           : constant := 5;
   Ring_Slots          : constant := 2 ** Slot_Bits;
   Max_Rings           : constant := 4;
   Max_Data_Pages      : constant := 256;
   Max_Arena_Bytes     : constant Unsigned_64 := Unsigned_64 (Max_Data_Pages) * Page_Bytes;

   subtype Ring_Count is Natural range 0 .. Max_Rings;
   subtype Ring_Index is Ring_Count range 1 .. Max_Rings;
   type Slot_Mask is array (Ring_Index) of Boolean;

   --  CuBit.Request_Channels page geometry for 32 x 32-byte SQ/CQ entries:
   --  page 0 = cacheline-separated header, page 1 = slot ring, page 2+ = arena.
   Client_Ring_Pages   : constant := 2;
   Server_Ring_Pages   : constant := 2;
   Client_Arena_Offset : constant := Client_Ring_Pages * Page_Bytes;
   Server_Arena_Offset : constant := Server_Ring_Pages * Page_Bytes;

   --  Submission opcodes.
   Op_Read  : constant Unsigned_16 := 1;
   Op_Write : constant Unsigned_16 := 2;
   Op_Flush : constant Unsigned_16 := 3;

   --  Submission flags.
   Flag_None : constant Unsigned_16 := 0;
   Flag_FUA  : constant Unsigned_16 := 1;

   --  Completion statuses.
   Status_OK        : constant Unsigned_32 := 0;
   Status_Error     : constant Unsigned_32 := 1;
   Status_Read_Only : constant Unsigned_32 := 2;

   --  Request payload carried inside CuBit.Submission_Queues.Submission (after
   --  the 8-byte Token): 24 bytes, so each SQE slot is 32 bytes.
   type Submission_Request is record
      First_Block  : Unsigned_64 := 0;
      Block_Count  : Unsigned_32 := 0;
      Arena_Offset : Unsigned_32 := 0;
      Opcode       : Unsigned_16 := 0;
      Flags        : Unsigned_16 := 0;
      Reserved     : Unsigned_32 := 0;
   end record with Size => 192, Alignment => 8, Convention => C;

   for Submission_Request use record
      First_Block  at 0  range 0 .. 63;
      Block_Count  at 8  range 0 .. 31;
      Arena_Offset at 12 range 0 .. 31;
      Opcode       at 16 range 0 .. 15;
      Flags        at 18 range 0 .. 15;
      Reserved     at 20 range 0 .. 31;
   end record;

   --  Result payload carried inside CuBit.Submission_Queues.Completion (after
   --  the 8-byte Token): 24 bytes, so each CQE slot is 32 bytes.
   type Completion_Result is record
      Moved       : Unsigned_64 := 0;
      Status      : Unsigned_32 := 0;
      Reserved_Lo : Unsigned_32 := 0;
      Reserved_Hi : Unsigned_64 := 0;
   end record with Size => 192, Alignment => 8, Convention => C;

   for Completion_Result use record
      Moved       at 0  range 0 .. 63;
      Status      at 8  range 0 .. 31;
      Reserved_Lo at 12 range 0 .. 31;
      Reserved_Hi at 16 range 0 .. 63;
   end record;

   package Queues is new CuBit.Submission_Queues
     (Request         => Submission_Request,
      Result          => Completion_Result,
      Submission_Bits => Slot_Bits,
      Completion_Bits => Slot_Bits);

   pragma Compile_Time_Error
     (Queues.Submission'Size /= 256
      or else Queues.Completion'Size /= 256
      or else Ring_Slots * (Queues.Submission'Size / 8) > Page_Bytes
      or else Ring_Slots * (Queues.Completion'Size / 8) > Page_Bytes,
      "Block ring SQ/CQ entries must be 32 bytes and fit inside 1 ring page");

   type Decoded_Kind is (Flush, Transfer, Refused_Read_Only, Rejected);

   type Decoded_Submission (Kind : Decoded_Kind := Rejected) is record
      case Kind is
         when Transfer =>
            Data         : Transfer_Request;
            Arena_Offset : Unsigned_64;
         when Flush | Refused_Read_Only | Rejected =>
            null;
      end case;
   end record;

   --  Validate a snapshotted submission request against the client's granted
   --  device view and mapped arena size.
   function Decode_Submission
     (Item        : Submission_Request;
      State       : Device_State;
      Arena_Bytes : Unsigned_64) return Decoded_Submission
   with
     Pre  => Arena_Bytes <= Max_Arena_Bytes,
     Post =>
       (case Decode_Submission'Result.Kind is
           when Flush =>
              State.Presence = Available and then Flushes (State),
           when Transfer =>
              Valid_Transfer (State, Decode_Submission'Result.Data)
              and then Decode_Submission'Result.Arena_Offset <= Arena_Bytes
              and then Bytes (Decode_Submission'Result.Data)
                       <= Arena_Bytes - Decode_Submission'Result.Arena_Offset,
           when Refused_Read_Only =>
              State.Presence = Available
              and then Item.Opcode = Op_Write
              and then Offers (State, FEATURE_READ_ONLY),
           when Rejected =>
              True);

   ---------------------------------------------------------------------------
   --  SPARK-verified Dekker multi-ring sleep guard.
   --  Rules out sleeping while any active ring is disarmed: Wait_Activity_Until
   --  accepts only an Armed_Wait permit authorized from a Wait_Guard satisfying
   --  Sleep_Allowed (every active ring armed and the control endpoint checked).
   --  Private so callers cannot forge Sleep_Allowed without stepping through
   --  Begin_Arm -> Note_Ring_Armed -> Note_Control_Checked.
   ---------------------------------------------------------------------------
   type Wait_Guard is private;

   function Active_Mask (G : Wait_Guard) return Slot_Mask;
   function Is_Active (G : Wait_Guard; Idx : Ring_Index) return Boolean;
   function Is_Armed (G : Wait_Guard; Idx : Ring_Index) return Boolean;
   function Control_Checked (G : Wait_Guard) return Boolean;

   function All_Disarmed (G : Wait_Guard) return Boolean is
     (for all I in Ring_Index => not Is_Armed (G, I));

   function All_Active_Armed (G : Wait_Guard) return Boolean is
     (for all I in Ring_Index => (if Is_Active (G, I) then Is_Armed (G, I)));

   function Sleep_Allowed (G : Wait_Guard) return Boolean is
     (All_Active_Armed (G) and then Control_Checked (G));

   function Begin_Arm (Active : Slot_Mask) return Wait_Guard
   with
     Post => Active_Mask (Begin_Arm'Result) = Active
             and then All_Disarmed (Begin_Arm'Result)
             and then not Control_Checked (Begin_Arm'Result);

   procedure Note_Ring_Armed (G : in out Wait_Guard; Idx : Ring_Index)
   with
     Pre  => Is_Active (G, Idx) and then not Control_Checked (G),
     Post => Active_Mask (G) = Active_Mask (G'Old)
             and then not Control_Checked (G)
             and then Is_Armed (G, Idx)
             and then (for all J in Ring_Index =>
                         (if J /= Idx then Is_Armed (G, J) = Is_Armed (G'Old, J)));

   procedure Abort_Arm (G : in out Wait_Guard)
   with
     Post => Active_Mask (G) = Active_Mask (G'Old)
             and then All_Disarmed (G)
             and then not Control_Checked (G);

   procedure Note_Control_Checked (G : in out Wait_Guard)
   with
     Pre  => All_Active_Armed (G),
     Post => Active_Mask (G) = Active_Mask (G'Old)
             and then (for all J in Ring_Index => Is_Armed (G, J) = Is_Armed (G'Old, J))
             and then Sleep_Allowed (G);

   procedure Complete_Sleep (G : in out Wait_Guard)
   with
     Pre  => Sleep_Allowed (G),
     Post => Active_Mask (G) = Active_Mask (G'Old)
             and then All_Disarmed (G)
             and then not Control_Checked (G);

   --  Ghost theorem: a guard that reaches Sleep_Allowed has armed every active
   --  ring in Active, and aborting or completing sleep restores All_Disarmed.
   procedure Lemma_Sleep_Requires_Every_Active_Ring_Armed
     (Active : Slot_Mask; Idx : Ring_Index)
   with
     Ghost, Global => null,
     Pre  => Active (Idx);

private

   type Wait_Guard is record
      Active  : Slot_Mask := [others => False];
      Armed   : Slot_Mask := [others => False];
      Checked : Boolean := False;
   end record;

   function Active_Mask (G : Wait_Guard) return Slot_Mask is (G.Active);
   function Is_Active (G : Wait_Guard; Idx : Ring_Index) return Boolean is (G.Active (Idx));
   function Is_Armed (G : Wait_Guard; Idx : Ring_Index) return Boolean is (G.Armed (Idx));
   function Control_Checked (G : Wait_Guard) return Boolean is (G.Checked);

   function Begin_Arm (Active : Slot_Mask) return Wait_Guard is
     ((Active => Active, Armed => [others => False], Checked => False));

end CuBit.Block_Ring_Layout;
