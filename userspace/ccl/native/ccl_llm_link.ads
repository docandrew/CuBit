with Interfaces;
with System;
with CuBit.Memory_Loans;
with CCL_Llm;

--  The native side of CCL_Llm: the exchanges this program follows, each
--  with the window it lends llm.svc, polled synchronously on wake.
package CCL_Llm_Link is
   use type Interfaces.Unsigned_64;
   subtype Slot_Index is Natural range 0 .. CCL_Llm.MAXIMUM_EXCHANGES - 1;

   --  Poll every active exchange; Progress is True when any advanced.
   procedure Poll_All (Progress : out Boolean);

   type Slot_State is record
      Used : Boolean := False;
      Exchange : Interfaces.Unsigned_64 := 0;
      --  Text_Ready bytes of text at the window's start, or the summary.
      Text_Ready : Natural := 0;
      Done : Boolean := False;
   end record;

   --  A window of Bytes (whole pages) for Slot, zeroed; Opened False when
   --  the heap has no room for it.
   procedure Open_Window (Slot : Slot_Index; Bytes : Positive; Opened : out Boolean);
   --  Wipe and free Slot's window and content (if not taken).
   procedure Close_Window (Slot : Slot_Index);
   function Window_Address (Slot : Slot_Index) return System.Address;
   function Window_Size (Slot : Slot_Index) return Natural;
   function Window_Buffer (Slot : Slot_Index) return CuBit.Memory_Loans.Buffer;

   --  The content received so far (taken: the caller owns it), and
   --  whether some was lost (beyond the ceiling, or no memory).
   procedure Take_Content (Slot : Slot_Index; Content : out CCL_Llm.Text_Access; Length : out Natural);
   function Content_Lost (Slot : Slot_Index) return Boolean;

   function State (Slot : Slot_Index) return Slot_State;
   procedure Set_State (Slot : Slot_Index; Item : Slot_State);
   --  Submit the next Pull for Slot (when none is pending and nothing waits).
   procedure Pull (Slot : Slot_Index);
end CCL_Llm_Link;
