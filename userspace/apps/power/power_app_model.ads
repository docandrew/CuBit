------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure model and formatting for power.app: maps CuBit.Power_Sources and
--  CuBit.CPU_Power snapshots into a CuBit.UI.Power_Topology graph and
--  human-readable telemetry strings.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CPU_Power;
with CuBit.Power_Sources;
with CuBit.UI.Power_Topology;

package Power_App_Model is
   package PS renames CuBit.Power_Sources;
   package CP renames CuBit.CPU_Power;
   package PT renames CuBit.UI.Power_Topology;

   procedure Build_Graph
     (Summary        : PS.Summary;
      Sources        : PS.Source_Array;
      Source_Total   : PS.Source_Count;
      Perf           : CP.CPU_Performance_Info;
      Perf_Available : Boolean;
      Graph          : out PT.Topology_Graph);

   function Supply_Name (S : PS.Supply) return String;
   function Source_Kind_Name (K : PS.Source_Kind) return String;
   function Source_State_Name (S : PS.Source_State) return String;
   function Freshness_Name (F : PS.Freshness) return String;
   function Transfer_Name (T : PS.Transfer_Reason) return String;
   function Profile_Label (P : CP.CPU_Profile) return String;

   function Format_Natural (Value : Natural) return String;
   function Format_Percent (PM : PS.Per_Mille) return String;
   function Format_Runtime (R : PS.Runtime) return String;
   function Format_Watts (Milliwatts : PS.Quantity) return String;
   function Format_Volts (Millivolts : PS.Quantity) return String;
   function Format_Watt_Hours (Milliwatt_Hours : PS.Quantity) return String;
   function Format_Health (Full_Energy, Design_Energy : PS.Quantity) return String;
   function Format_Conditions (C : PS.Conditions) return String;
   function Format_CPU_Banner
     (Perf : CP.CPU_Performance_Info; Available : Boolean) return String;

end Power_App_Model;
