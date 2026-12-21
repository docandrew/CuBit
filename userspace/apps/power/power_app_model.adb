------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure model and formatting implementation for power.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Power_App_Model is
   use type PS.Source_Kind, PS.Source_State, PS.Flag, PS.Freshness,
            PS.Runtime_Kind, PS.Supply, PS.Transfer_Reason,
            CP.ABI.CPU_Profile, CP.Megahertz, PT.Flow_State;

   function Format_Natural (Value : Natural) return String is
      Raw : constant String := Natural'Image (Value);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Format_Natural;

   function Format_U32 (Value : Unsigned_32) return String is
      Raw : constant String := Unsigned_32'Image (Value);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Format_U32;

   function Two_Digits (Value : Natural) return String is
      Clamped : constant Natural := Value mod 100;
      Hi      : constant Character := Character'Val (Character'Pos ('0') + Clamped / 10);
      Lo      : constant Character := Character'Val (Character'Pos ('0') + Clamped mod 10);
   begin
      return [Hi, Lo];
   end Two_Digits;

   function Supply_Name (S : PS.Supply) return String is
   begin
      case S is
         when PS.Mains   => return "Plugged In";
         when PS.Battery => return "Battery";
         when PS.Unknown => return "Unknown";
      end case;
   end Supply_Name;

   function Source_Kind_Name (K : PS.Source_Kind) return String is
   begin
      case K is
         when PS.Internal_Battery => return "Internal Battery";
         when PS.AC_Adapter       => return "AC Adapter";
         when PS.UPS              => return "UPS";
         when PS.External_Battery => return "External Battery";
      end case;
   end Source_Kind_Name;

   function Source_State_Name (S : PS.Source_State) return String is
   begin
      case S is
         when PS.Online       => return "Online";
         when PS.Offline      => return "Offline";
         when PS.On_Battery   => return "On Battery";
         when PS.Charging     => return "Charging";
         when PS.Discharging  => return "Discharging";
         when PS.Full         => return "Full";
         when PS.Not_Charging => return "Not Charging";
         when PS.Unknown      => return "Unknown";
      end case;
   end Source_State_Name;

   function Freshness_Name (F : PS.Freshness) return String is
   begin
      case F is
         when PS.Fresh   => return "Fresh";
         when PS.Stale   => return "Stale (last reading)";
         when PS.Unknown => return "Unknown";
      end case;
   end Freshness_Name;

   function Transfer_Name (T : PS.Transfer_Reason) return String is
   begin
      case T is
         when PS.Unknown         => return "--";
         when PS.None_Recorded   => return "None recorded";
         when PS.Input_Voltage   => return "Input voltage";
         when PS.Input_Frequency => return "Input frequency";
         when PS.Self_Test       => return "Self test";
         when PS.Other           => return "Other";
      end case;
   end Transfer_Name;

   function Profile_Label (P : CP.CPU_Profile) return String is
   begin
      case P is
         when CP.ABI.Efficiency  => return "Efficiency";
         when CP.ABI.Balanced    => return "Balanced";
         when CP.ABI.Performance => return "Performance";
      end case;
   end Profile_Label;

   function Format_Percent (PM : PS.Per_Mille) return String is
   begin
      if not PM.Known then
         return "--%";
      end if;
      return Format_Natural (Natural (PM.Value / 10)) & "%";
   end Format_Percent;

   function Format_Runtime (R : PS.Runtime) return String is
      Suffix : constant String :=
        (case R.Kind is
           when PS.To_Empty => " left",
           when PS.To_Full  => " to full",
           when PS.Unknown  => "");
      Total_Min : Natural;
      Hours     : Natural;
      Minutes   : Natural;
   begin
      if R.Kind = PS.Unknown then
         return "--";
      end if;
      Total_Min := Natural (R.Seconds / 60);
      Hours     := Total_Min / 60;
      Minutes   := Total_Min mod 60;
      if Hours > 0 then
         return Format_Natural (Hours) & " h " & Format_Natural (Minutes) & " min" & Suffix;
      end if;
      return Format_Natural (Minutes) & " min" & Suffix;
   end Format_Runtime;

   function Format_Watts (Milliwatts : PS.Quantity) return String is
      Whole  : Unsigned_32;
      Tenths : Unsigned_32;
   begin
      if not Milliwatts.Known then
         return "--";
      end if;
      Whole  := Milliwatts.Value / 1_000;
      Tenths := (Milliwatts.Value mod 1_000) / 100;
      return Format_U32 (Whole) & "." & Format_U32 (Tenths) & " W";
   end Format_Watts;

   function Format_Volts (Millivolts : PS.Quantity) return String is
      Whole  : Unsigned_32;
      Hunds  : Natural;
   begin
      if not Millivolts.Known then
         return "--";
      end if;
      Whole := Millivolts.Value / 1_000;
      Hunds := Natural ((Millivolts.Value mod 1_000) / 10);
      return Format_U32 (Whole) & "." & Two_Digits (Hunds) & " V";
   end Format_Volts;

   function Format_Watt_Hours (Milliwatt_Hours : PS.Quantity) return String is
      Whole  : Unsigned_32;
      Tenths : Unsigned_32;
   begin
      if not Milliwatt_Hours.Known then
         return "--";
      end if;
      Whole  := Milliwatt_Hours.Value / 1_000;
      Tenths := (Milliwatt_Hours.Value mod 1_000) / 100;
      return Format_U32 (Whole) & "." & Format_U32 (Tenths) & " Wh";
   end Format_Watt_Hours;

   function Format_Health (Full_Energy, Design_Energy : PS.Quantity) return String is
      Pct : Unsigned_64;
   begin
      if not Full_Energy.Known or else not Design_Energy.Known
        or else Design_Energy.Value = 0
      then
         return "--";
      end if;
      Pct := (Unsigned_64 (Full_Energy.Value) * 100) / Unsigned_64 (Design_Energy.Value);
      if Pct > 100 then
         Pct := 100;
      end if;
      return Format_Natural (Natural (Pct)) & "% of design";
   end Format_Health;

   function Format_Conditions (C : PS.Conditions) return String is
      Buf : String (1 .. 64) := [others => ' '];
      Len : Natural := 0;

      procedure Append (Word : String) is
      begin
         if Len > 0 and then Len + 2 <= Buf'Length then
            Buf (Len + 1 .. Len + 2) := ", ";
            Len := Len + 2;
         end if;
         if Len + Word'Length <= Buf'Length then
            Buf (Len + 1 .. Len + Word'Length) := Word;
            Len := Len + Word'Length;
         end if;
      end Append;
   begin
      if C.Low = PS.Set then
         Append ("Low");
      end if;
      if C.Replace = PS.Set then
         Append ("Replace");
      end if;
      if C.Overload = PS.Set then
         Append ("Overload");
      end if;
      if C.Bypass = PS.Set then
         Append ("Bypass");
      end if;
      if Len = 0 then
         return "Normal";
      end if;
      return Buf (1 .. Len);
   end Format_Conditions;

   function Format_CPU_Banner
     (Perf : CP.CPU_Performance_Info; Available : Boolean) return String
   is
   begin
      if not Available then
         return "CPU telemetry unavailable";
      end if;
      declare
         Speed : constant String :=
           (if Perf.Effective_MHz > 0
            then Format_Natural (Natural (Perf.Effective_MHz)) & " MHz"
            elsif Perf.Base_MHz > 0
            then Format_Natural (Natural (Perf.Base_MHz)) & " MHz base"
            else "speed n/a");
         Range_Text : constant String :=
           (if Perf.Min_MHz > 0 and then Perf.Max_MHz > 0
            then " (" & Format_Natural (Natural (Perf.Min_MHz)) & "-" &
                 Format_Natural (Natural (Perf.Max_MHz)) & " MHz)"
            else "");
         Turbo_Text : constant String :=
           (if not Perf.Turbo_Supported then ""
            elsif Perf.Turbo_Enabled then " · Turbo on"
            else " · Turbo off");
      begin
         return Profile_Label (Perf.Profile) & " · " & Speed & Range_Text & Turbo_Text;
      end;
   end Format_CPU_Banner;

   function Flow_For_Source (S : PS.Source) return PT.Flow_State is
   begin
      if S.Condition.Low = PS.Set or else S.Condition.Overload = PS.Set then
         return PT.Critical;
      end if;
      if S.Fresh = PS.Stale then
         return PT.Stale;
      end if;
      case S.State is
         when PS.Online | PS.Full | PS.Not_Charging => return PT.Online;
         when PS.Charging                           => return PT.Charging;
         when PS.Discharging | PS.On_Battery        => return PT.On_Battery;
         when PS.Offline                            => return PT.Offline;
         when PS.Unknown                            => return PT.Unknown;
      end case;
   end Flow_For_Source;

   function Node_Kind_For (K : PS.Source_Kind) return PT.Node_Kind is
   begin
      case K is
         when PS.AC_Adapter       => return PT.AC_Adapter;
         when PS.UPS              => return PT.UPS;
         when PS.Internal_Battery => return PT.Internal_Battery;
         when PS.External_Battery => return PT.External_Battery;
      end case;
   end Node_Kind_For;

   function Column_For (K : PS.Source_Kind) return PT.Column_Index is
   begin
      case K is
         when PS.AC_Adapter | PS.UPS               => return 1;
         when PS.Internal_Battery | PS.External_Battery => return 2;
      end case;
   end Column_For;

   function Node_Title (S : PS.Source) return String is
      Raw : constant String := PS.Image (S.Name);
   begin
      if Raw'Length > 0 then
         return Raw;
      end if;
      return Source_Kind_Name (S.Kind);
   end Node_Title;

   function Format_Short_Runtime (R : PS.Runtime) return String is
      Total_Min : Natural;
      Hours     : Natural;
      Minutes   : Natural;
   begin
      if R.Kind = PS.Unknown then
         return "";
      end if;
      Total_Min := Natural (R.Seconds / 60);
      Hours     := Total_Min / 60;
      Minutes   := Total_Min mod 60;
      if Hours > 0 then
         return Format_Natural (Hours) & "h " & Format_Natural (Minutes) & "m";
      end if;
      return Format_Natural (Minutes) & "m";
   end Format_Short_Runtime;

   function Node_Subtitle (S : PS.Source) return String is
      Base : constant String := Source_State_Name (S.State);
   begin
      if S.Left.Kind /= PS.Unknown then
         return Base & " · " & Format_Short_Runtime (S.Left);
      elsif S.Rate.Known and then S.Rate.Value > 0 then
         return Base & " · " & Format_Watts (S.Rate);
      elsif S.Fresh = PS.Stale then
         return Base & " (stale)";
      else
         return Base;
      end if;
   end Node_Subtitle;

   procedure Build_Graph
     (Summary        : PS.Summary;
      Sources        : PS.Source_Array;
      Source_Total   : PS.Source_Count;
      Perf           : CP.CPU_Performance_Info;
      Perf_Available : Boolean;
      Graph          : out PT.Topology_Graph)
   is
      Host_Idx      : Natural := 0;
      AC_Indices    : array (1 .. PT.Maximum_Nodes) of Natural := [others => 0];
      AC_Count      : Natural := 0;
      Batt_Indices  : array (1 .. PT.Maximum_Nodes) of Natural := [others => 0];
      Batt_Count    : Natural := 0;
      UPS_Indices   : array (1 .. PT.Maximum_Nodes) of Natural := [others => 0];
      UPS_Count     : Natural := 0;
      Host_State    : PT.Flow_State := PT.Online;
      Host_Subtitle : String (1 .. 48) := [others => ' '];
      Host_Sub_Len  : Natural := 0;
   begin
      PT.Clear (Graph);

      --  Add upstream power sources first.
      for I in 1 .. Source_Total loop
         declare
            S         : constant PS.Source := Sources (I);
            Node      : PT.Topology_Node;
            Idx       : Natural := 0;
            Has_Meter : Boolean := False;
            Pct       : Natural := 0;
            M_Label   : PT.Label_Text := PT.Make_Text ("");
         begin
            if S.Charge.Known then
               Has_Meter := True;
               Pct := Natural'Min (100, Natural (S.Charge.Value / 10));
               M_Label := PT.Make_Text (Format_Percent (S.Charge));
            elsif S.Load.Known then
               Has_Meter := True;
               Pct := Natural'Min (100, Natural (S.Load.Value / 10));
               M_Label := PT.Make_Text ("Load " & Format_Percent (S.Load));
            end if;

            Node :=
              (Kind          => Node_Kind_For (S.Kind),
               State         => Flow_For_Source (S),
               Column        => Column_For (S.Kind),
               Source_Index  => I,
               Title         => PT.Make_Text (Node_Title (S)),
               Subtitle      => PT.Make_Text (Node_Subtitle (S)),
               Has_Meter     => Has_Meter,
               Meter_Percent => Pct,
               Meter_Label   => M_Label);

            PT.Add_Node (Graph, Node, Idx);
            if Idx /= 0 then
               case S.Kind is
                  when PS.AC_Adapter =>
                     AC_Count := AC_Count + 1;
                     AC_Indices (AC_Count) := Idx;
                  when PS.UPS =>
                     UPS_Count := UPS_Count + 1;
                     UPS_Indices (UPS_Count) := Idx;
                  when PS.Internal_Battery | PS.External_Battery =>
                     Batt_Count := Batt_Count + 1;
                     Batt_Indices (Batt_Count) := Idx;
               end case;
            end if;
         end;
      end loop;

      --  Determine host state & subtitle.
      if Summary.Low = PS.Set then
         Host_State := PT.Critical;
      elsif Summary.Runs_On = PS.Battery then
         Host_State := PT.On_Battery;
      elsif Summary.Runs_On = PS.Mains then
         Host_State := PT.Online;
      elsif Source_Total = 0 then
         Host_State := PT.Online;
      else
         Host_State := PT.Unknown;
      end if;

      declare
         Sub : constant String :=
           (if Perf_Available and then Natural (Perf.Online_CPUs) > 0
            then Format_Natural (Natural (Perf.Online_CPUs)) & " CPUs"
            elsif Perf_Available and then Perf.Effective_MHz > 0
            then Format_Natural (Natural (Perf.Effective_MHz)) & " MHz"
            else "System");
      begin
         Host_Sub_Len := Natural'Min (Sub'Length, Host_Subtitle'Length);
         Host_Subtitle (1 .. Host_Sub_Len) := Sub (Sub'First .. Sub'First + Host_Sub_Len - 1);
      end;

      declare
         Host_Node : constant PT.Topology_Node :=
           (Kind          => PT.Host,
            State         => Host_State,
            Column        => 3,
            Source_Index  => 0,
            Title         => PT.Make_Text ("This Machine"),
            Subtitle      => PT.Make_Text (Host_Subtitle (1 .. Host_Sub_Len)),
            Has_Meter     => Perf_Available and then Perf.Max_MHz > 0 and then Perf.Effective_MHz > 0,
            Meter_Percent =>
              (if Perf_Available and then Perf.Max_MHz > 0
               then Natural'Min (100, (Natural (Perf.Effective_MHz) * 100) / Natural (Perf.Max_MHz))
               else 0),
            Meter_Label   =>
              (if Perf_Available and then Perf.Effective_MHz > 0
               then PT.Make_Text (Format_Natural (Natural (Perf.Effective_MHz)) & " MHz")
               else PT.Make_Text ("")));
      begin
         PT.Add_Node (Graph, Host_Node, Host_Idx);
      end;

      if Host_Idx = 0 then
         return;
      end if;

      --  Connect AC adapters -> batteries (charging/holding) and -> Host.
      for A in 1 .. AC_Count loop
         declare
            A_Idx : constant PT.Node_Index := AC_Indices (A);
            A_State : constant PT.Flow_State := Graph.Nodes (A_Idx).State;
         begin
            if Batt_Count > 0 then
               for B in 1 .. Batt_Count loop
                  declare
                     B_Idx : constant PT.Node_Index := Batt_Indices (B);
                     B_Src : constant PS.Source := Sources (Graph.Nodes (B_Idx).Source_Index);
                     Edge_S : constant PT.Flow_State :=
                       (if A_State /= PT.Online then PT.Offline
                        elsif B_Src.State = PS.Charging then PT.Charging
                        else PT.Online);
                  begin
                     PT.Add_Edge (Graph, A_Idx, B_Idx, Edge_S);
                  end;
               end loop;
            else
               PT.Add_Edge (Graph, A_Idx, Host_Idx, A_State);
            end if;
         end;
      end loop;

      --  Connect UPS devices -> Batteries (if present) or directly -> Host.
      for U in 1 .. UPS_Count loop
         declare
            U_Idx   : constant PT.Node_Index := UPS_Indices (U);
            U_State : constant PT.Flow_State := Graph.Nodes (U_Idx).State;
         begin
            if Batt_Count > 0 then
               for B in 1 .. Batt_Count loop
                  declare
                     B_Idx  : constant PT.Node_Index := Batt_Indices (B);
                     B_Src  : constant PS.Source := Sources (Graph.Nodes (B_Idx).Source_Index);
                     Edge_S : constant PT.Flow_State :=
                       (if U_State = PT.Offline then PT.Offline
                        elsif B_Src.State = PS.Charging then PT.Charging
                        else U_State);
                  begin
                     PT.Add_Edge (Graph, U_Idx, B_Idx, Edge_S);
                  end;
               end loop;
            else
               PT.Add_Edge (Graph, U_Idx, Host_Idx, U_State);
            end if;
         end;
      end loop;

      --  Connect batteries -> Host.
      for B in 1 .. Batt_Count loop
         declare
            B_Idx : constant PT.Node_Index := Batt_Indices (B);
            B_Src : constant PS.Source := Sources (Graph.Nodes (B_Idx).Source_Index);
            Edge_S : constant PT.Flow_State :=
              (if B_Src.Condition.Low = PS.Set then PT.Critical
               elsif B_Src.State = PS.Discharging then PT.On_Battery
               elsif Summary.Runs_On = PS.Mains then PT.Online
               else Graph.Nodes (B_Idx).State);
         begin
            PT.Add_Edge (Graph, B_Idx, Host_Idx, Edge_S);
         end;
      end loop;
   end Build_Graph;

end Power_App_Model;
