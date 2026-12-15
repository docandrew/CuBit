pragma Ada_2022;
with System;
with System.Storage_Elements;
with Interfaces;

package body CuBit.Readiness is
   use type Interfaces.Unsigned_64;
   use type RP.Count;

   Page : RP.Readiness_Page
     with Import, Volatile, Async_Writers,
          Address => System.Storage_Elements.To_Address (RP.Page_Address);

   function Available return Boolean is (Page.Version = RP.Layout_Version);

   function Produced (Class : Queue_Class) return Count is
      Value : constant Count := Page.Produced (Class);
   begin
      return (if Available then Value else Count'Last);
   end Produced;

   --  Entries waits took (Note_Taken), for every tracker; added atomically
   --  (any thread may wait).
   Taken_By_Waits : RP.Produced_Counts := [others => 0] with Volatile;

   function Taken (Class : Queue_Class) return Count is (Taken_By_Waits (Class));

   function Pending (T : Tracker; Class : Queue_Class) return Boolean is
     (not Available or else
      RP.Behind (Page.Produced (Class), T.Consumed (Class) + Taken (Class)));

   procedure Took (T : in out Tracker; Class : Queue_Class) is
   begin
      if Available then
         T.Consumed (Class) := RP.Next (T.Consumed (Class));
      end if;
   end Took;

   SEQ_CST : constant := 5;

   function Atomic_Fetch_Add_8
     (Ptr : System.Address; Val : Count; Model : Integer) return Count
   with Import, Convention => Intrinsic, External_Name => "__atomic_fetch_add_8";

   procedure Note_Taken (Class : Queue_Class) is
      Ignore : constant Count :=
        Atomic_Fetch_Add_8 (Taken_By_Waits (Class)'Address, 1, SEQ_CST);
   begin
      null;
   end Note_Taken;

   procedure Caught_Up (T : in out Tracker; Class : Queue_Class; Seen : Count) is
      By_Waits : constant Count := Taken (Class);
   begin
      if Available and then Seen /= Count'Last and then Seen >= By_Waits
        and then Seen - By_Waits > T.Consumed (Class)
      then
         T.Consumed (Class) := Seen - By_Waits;
      end if;
   end Caught_Up;

   function Wake_Generation return Count is
     (if Available then Page.Wake_Generation else 0);

end CuBit.Readiness;
