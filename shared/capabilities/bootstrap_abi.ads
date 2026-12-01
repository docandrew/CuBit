------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Bootstrap meeting ABI (IPC revision 2, E9): initial capability delivery
--  from launcher to newly resumed child over the child's own endpoint.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Bootstrap_ABI with Pure, SPARK_Mode is

   --  Call label on the child's own endpoint during startup before main runs.
   --  Request: tag.label = Bootstrap_Label, tag.length = N (1 .. 4),
   --           words (0 .. N - 1) = 1-based target slot/entry index for each
   --           carried handle in the Transfer_List.
   --  Reply:   tag.label = Bootstrap_Label, tag.length = 0.
   Bootstrap_Label : constant Unsigned_32 := 16#1320#;

   --  Batch 0 (IPC revision 2, M3): delivers the child's launch envelope as a
   --  read-only CAP_MEMORY handle before capability batches.
   --  Request: tag.label = Envelope_Label, tag.length = 1,
   --           words (0) = Envelope_Bytes (0 => no handle; > 0 => 1 RO CAP_MEMORY).
   --  Reply:   tag.label = Envelope_Label, tag.length = 0.
   Envelope_Label  : constant Unsigned_32 := 16#1321#;

   --  Sentinel handle-word generation placed in a child's launch block /
   --  startup table for each capability that arrives in the bootstrap meeting.
   --  Never collides with a real kernel handle (Capability_ABI.No_Such_Call is
   --  Unsigned_64'Last; normal generations start at 1).
   Pending_Generation : constant Unsigned_64 := 16#FFFF_FFFE#;

   function Pending_Word (Index : Unsigned_64) return Unsigned_64 is
     (Shift_Left (Pending_Generation, 32) or (Index and 16#FFFF_FFFF#));

   function Is_Pending_Word (Word : Unsigned_64) return Boolean is
     (Shift_Right (Word, 32) = Pending_Generation);

   function Pending_Index (Word : Unsigned_64) return Unsigned_64 is
     (Word and 16#FFFF_FFFF#);

   --  Maximum handles exchanged in one bootstrap meeting, bounded by both
   --  Capability_ABI.Max_Message_Handles (64) and Capability_Tables'
   --  Reserve_Budget (Handle_Limit / 4) so tight handle limits always fit.
   Max_Transfer_Handles : constant := 64;
   Reserve_Divisor      : constant := 4;
   function Max_Batch_Handles (Handle_Limit : Unsigned_64) return Positive is
     (if Handle_Limit / Reserve_Divisor = 0 then 1
      elsif Handle_Limit / Reserve_Divisor >= Max_Transfer_Handles then Max_Transfer_Handles
      else Positive (Handle_Limit / Reserve_Divisor));

end Bootstrap_ABI;
