------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CCL.Reactive_Session with SPARK_Mode => On is

   function Classify_Auto_Live
     (Watch           : CCL.Sessions.Watch_Kind;
      Has_Live_Parent : Boolean) return Auto_Live_Spec
   is
   begin
      case Watch is
         when CCL.Sessions.Watch_FS_Path | CCL.Sessions.Watch_Stream =>
            return (Live => True, Event_Driven => True, Interval_Ms => 0);
         when CCL.Sessions.Watch_Logs | CCL.Sessions.Watch_Processes =>
            return (Live => True, Event_Driven => False, Interval_Ms => 2_000);
         when CCL.Sessions.No_Watch =>
            if Has_Live_Parent then
               return (Live => True, Event_Driven => True, Interval_Ms => 0);
            else
               return (Live => False, Event_Driven => False, Interval_Ms => 0);
            end if;
      end case;
   end Classify_Auto_Live;

   function Watch_Name (W : CCL.Sessions.Watch_Kind) return String is
     (case W is
         when CCL.Sessions.No_Watch        => "none",
         when CCL.Sessions.Watch_FS_Path   => "fs",
         when CCL.Sessions.Watch_Logs      => "logs",
         when CCL.Sessions.Watch_Processes => "processes",
         when CCL.Sessions.Watch_Stream    => "stream");

   function Is_Prelude_Help_Command (Source : String) return Boolean is
      First : Integer := Source'First;
      Last  : Integer := Source'Last;
   begin
      while First <= Last and then Source (First) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         First := First + 1;
      end loop;
      while Last >= First and then Source (Last) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return False;
      end if;
      declare
         T : constant String := Source (First .. Last);
      begin
         return T = ":prelude" or else T = ":aliases" or else T = ":help" or else T = "help";
      end;
   end Is_Prelude_Help_Command;

   procedure Build_And_Plan_Downstream
     (S           : CCL.Sessions.Session;
      Graph       : in out DAG.Graph;
      Changed     : Changed_Flags;
      Order       : out DAG.Node_List;
      Order_Count : out DAG.Node_Count)
   is
      Count      : constant CCL.Sessions.History_Count := CCL.Sessions.Length (S);
      Roots      : DAG.Node_List (1 .. CCL.Sessions.Maximum_History) := [others => 1];
      Root_Count : DAG.Node_Count := 0;
      Added      : Boolean;
   begin
      Order := [others => 1];
      Order_Count := 0;
      DAG.Clear (Graph);
      if Count = 0 then
         return;
      end if;

      for J in 1 .. Count loop
         if Changed (J) then
            Root_Count := Root_Count + 1;
            Roots (Root_Count) := J;
         end if;
         declare
            E     : CCL.Sessions.Submission;
            Found : Boolean;
         begin
            CCL.Sessions.Recall (S, J, E, Found);
            if Found and then not E.Deleted then
               for D in 1 .. E.Dep_Count loop
                  declare
                     U : constant CCL.Sessions.History_Count :=
                       CCL.Sessions.Index_Of_Cell (S, E.Deps (D));
                  begin
                     if U in 1 .. Count then
                        DAG.Add_Dependency (Graph, U, J, Added);
                     end if;
                  end;
               end loop;
            end if;
         end;
      end loop;

      if Root_Count > 0 then
         DAG.Plan_Downstream (Graph, Roots, Root_Count, Order, Order_Count);
      end if;
   end Build_And_Plan_Downstream;

   function Has_Changed_Upstream
     (S           : CCL.Sessions.Session;
      Entry_Value : CCL.Sessions.Submission;
      Changed     : Changed_Flags) return Boolean
   is
      Count : constant CCL.Sessions.History_Count := CCL.Sessions.Length (S);
   begin
      if Entry_Value.Deleted or else Count = 0 then
         return False;
      end if;
      for D in 1 .. Entry_Value.Dep_Count loop
         declare
            U : constant CCL.Sessions.History_Count :=
              CCL.Sessions.Index_Of_Cell (S, Entry_Value.Deps (D));
         begin
            if U in 1 .. Count and then Changed (U) then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Has_Changed_Upstream;

end CCL.Reactive_Session;
