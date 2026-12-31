------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Child_Table with SPARK_Mode is

   function Spare (T : Table; Parent : POSIX_PID) return Interfaces.C.int is
   begin
      if T.Live_Count + T.Ended_Count < Capacity then
         --  At most Capacity - 1 children and the parent can occupy
         --  these Capacity + 1 candidates. Slot zero is never a real
         --  process, so low-byte-zero candidates normally succeed first.
         for K in 1 .. Capacity + 1 loop
            declare
               Candidate : constant POSIX_PID := Interfaces.C.int (K * 256);
            begin
               if Candidate /= Parent and then not Reserved (T, Candidate) then
                  return Candidate;
               end if;
            end;
         end loop;
      end if;
      return 0;
   end Spare;

   procedure Started (T : in out Table; Process : Process_ID;
                      Fallback : POSIX_PID; PID : out POSIX_PID) is
      Preferred : constant POSIX_PID := POSIX_Of (Process);
   begin
      PID := (if Reserved (T, Preferred) then Fallback else Preferred);
      T.Live_Count := T.Live_Count + 1;
      T.Live (T.Live_Count) := (Process, PID);
   end Started;

   procedure Exited (T : in out Table; Report : CuBit.Child_Exits.Report) is
      use CuBit.Child_Exits;
      Status : Wait_Status;
   begin
      if not Is_Process (Report.Process)
        or else T.Ended_Count = Capacity
      then
         return;
      end if;
      Status := (case Report.Kind is
                   when Exited  =>
                     Wait_Status (Report.Code * 2 ** Status_Code_Shift),
                   when Stopped => Killed_Status);
      for K in 1 .. T.Live_Count loop
         if T.Live (K).Process = Report.Process then
            T.Ended_Count := T.Ended_Count + 1;
            T.Ended (T.Ended_Count) := (Report.Process, T.Live (K).PID, Status);
            --  The last live child takes its place.
            T.Live (K) := T.Live (T.Live_Count);
            T.Live_Count := T.Live_Count - 1;
            return;
         end if;
         pragma Loop_Invariant (T = T'Loop_Entry);
      end loop;
   end Exited;

   procedure Take (T : in out Table; Wanted : Interfaces.C.int;
                   Found : out Interfaces.C.int; Status : out Wait_Status)
   is
   begin
      Found := 0;
      Status := 0;
      for K in 1 .. T.Ended_Count loop
         if Is_Process (T.Ended (K).Process)
           and then (Wanted <= 0 or else T.Ended (K).PID = Wanted)
         then
            Found := T.Ended (K).PID;
            Status := T.Ended (K).Status;
            --  Oldest first: the later ones move up.
            for J in K .. T.Ended_Count - 1 loop
               T.Ended (J) := T.Ended (J + 1);
               pragma Loop_Invariant (T.Live = T.Live'Loop_Entry
                                      and then T.Live_Count = T.Live_Count'Loop_Entry
                                      and then T.Ended_Count = T.Ended_Count'Loop_Entry);
            end loop;
            T.Ended_Count := T.Ended_Count - 1;
            return;
         end if;
         pragma Loop_Invariant (T = T'Loop_Entry and then Found = 0);
      end loop;
   end Take;

end CuBit.Child_Table;
