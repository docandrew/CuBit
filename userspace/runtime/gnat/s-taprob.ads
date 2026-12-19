------------------------------------------------------------------------------
--  CuBit userspace runtime: protected objects without entries.
--
--  Locks via CuBit.Futex_Locks across threads while preserving RM 9.5.1
--  same-thread nested protected call detection (Program_Error).
--  Keep this spec free of extra with/use clauses so GNAT protected-object
--  expansion (Rtsfind) never alters caller visibility.
------------------------------------------------------------------------------
package System.Tasking.Protected_Objects is
   pragma Preelaborate;

   type Protection is limited private;
   type Protection_Access is access all Protection;
   Null_PO : constant Protection_Access := null;

   function Get_Ceiling
     (Object : Protection_Access) return System.Any_Priority;

   procedure Initialize_Protection
     (Object           : Protection_Access;
      Ceiling_Priority : Integer);

   procedure Finalize_Protection (Object : in out Protection);

   procedure Lock (Object : Protection_Access);
   procedure Lock_Read_Only (Object : Protection_Access);
   procedure Set_Ceiling
     (Object : Protection_Access;
      Prio   : System.Any_Priority);
   procedure Unlock (Object : Protection_Access);

private
   type Lock_Word is mod 2 ** 32 with Atomic, Size => 32;
   type Thread_Word is mod 2 ** 64 with Atomic, Size => 64;

   type Protection is record
      Ceiling      : System.Any_Priority := System.Any_Priority'Last;
      Lock_State   : aliased Lock_Word := 0;
      Owner_Thread : aliased Thread_Word := 0;
   end record;
end System.Tasking.Protected_Objects;
