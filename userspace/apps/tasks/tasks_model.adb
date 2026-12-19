------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Tasks_Model (pure, zero heap allocation).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Tasks_Model is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Haystack'Length < Needle'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Matched : Boolean := True;
         begin
            for Offset in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Start + Offset)) /=
                  To_Lower (Needle (Needle'First + Offset))
               then
                  Matched := False;
                  exit;
               end if;
            end loop;
            if Matched then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Ends_With (Text, Suffix : String) return Boolean is
     (Text'Length >= Suffix'Length
      and then Text (Text'Last - Suffix'Length + 1 .. Text'Last) = Suffix);

   function Compare_CI (Left, Right : String) return Integer is
      Min_Len : constant Natural := Natural'Min (Left'Length, Right'Length);
   begin
      for I in 0 .. Min_Len - 1 loop
         declare
            A : constant Character := To_Lower (Left (Left'First + I));
            B : constant Character := To_Lower (Right (Right'First + I));
         begin
            if A < B then
               return -1;
            elsif A > B then
               return 1;
            end if;
         end;
      end loop;
      if Left'Length < Right'Length then
         return -1;
      elsif Left'Length > Right'Length then
         return 1;
      end if;
      return 0;
   end Compare_CI;

   function Preset_Columns (P : Column_Preset) return Visible_Column_List is
     (case P is
        when Preset_Default =>
          [Col_Name, Col_PID, Col_Zone, Col_State, Col_Class, Col_Memory, Col_Latency, Col_Uptime],
        when Preset_Performance =>
          [Col_Name, Col_PID, Col_State, Col_Class, Col_CPU_Core, Col_Memory, Col_Latency, Col_Uptime],
        when Preset_System =>
          [Col_Name, Col_PID, Col_Launcher, Col_Zone, Col_State, Col_Class, Col_Memory, Col_Uptime],
        when Preset_Telemetry =>
          [Col_Name, Col_Zone, Col_Memory, Col_Latency, Col_CPU_Pct, Col_Power, Col_GPU, Col_IO_Lat]);

   function Preset_Name (P : Column_Preset) return String is
     (case P is
        when Preset_Default     => "Cols: Default",
        when Preset_Performance => "Cols: Perf",
        when Preset_System      => "Cols: System",
        when Preset_Telemetry   => "Cols: Telemetry");

   procedure Initialize (M : out Model_State) is
   begin
      M := (others => <>);
      M.Preset := Preset_Default;
      M.Columns := Preset_Columns (Preset_Default);
      M.Sort_Column := Col_Memory;
      M.Sort_Ascending := False;
      Register_Zone (M, Domain_Word => 0, Label => "System", Is_System => True, Frozen => False);
   end Initialize;

   procedure Clear_Zones (M : in out Model_State) is
   begin
      M.Zone_Total := 0;
      Register_Zone (M, Domain_Word => 0, Label => "System", Is_System => True, Frozen => False);
   end Clear_Zones;

   procedure Register_Zone
     (M           : in out Model_State;
      Domain_Word : Unsigned_64;
      Label       : String;
      Is_System   : Boolean := False;
      Frozen      : Boolean := False)
   is
      Existing : constant Natural := Find_Zone_By_Domain (M, Domain_Word);
      Slot     : Natural := Existing;
      Len      : constant Natural := Natural'Min (Label'Length, Max_Zone_Len);
   begin
      if Slot = 0 then
         if M.Zone_Total = Max_Zones then
            return;
         end if;
         M.Zone_Total := M.Zone_Total + 1;
         Slot := M.Zone_Total;
         M.Zones (Slot) := (others => <>);
      end if;
      M.Zones (Slot).Domain_Word := Domain_Word;
      M.Zones (Slot).Label := [others => ' '];
      if Len > 0 then
         M.Zones (Slot).Label (1 .. Len) := Label (Label'First .. Label'First + Len - 1);
      end if;
      M.Zones (Slot).Label_Len := Len;
      M.Zones (Slot).Is_System := Is_System or else Domain_Word = 0;
      M.Zones (Slot).Frozen := Frozen;
   end Register_Zone;

   function Find_Zone_By_Domain (M : Model_State; Domain_Word : Unsigned_64) return Natural is
   begin
      for I in 1 .. M.Zone_Total loop
         if M.Zones (I).Domain_Word = Domain_Word then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Zone_By_Domain;

   function Zone_Label (M : Model_State; Slot : Natural) return String is
   begin
      if Slot in 1 .. M.Zone_Total and then M.Zones (Slot).Label_Len > 0 then
         return M.Zones (Slot).Label (1 .. M.Zones (Slot).Label_Len);
      end if;
      return "System";
   end Zone_Label;

   function Zone_Is_Frozen (M : Model_State; Slot : Natural) return Boolean is
     (Slot in 1 .. M.Zone_Total and then M.Zones (Slot).Frozen);

   function Zone_Is_System (M : Model_State; Slot : Natural) return Boolean is
     (if Slot in 1 .. M.Zone_Total then M.Zones (Slot).Is_System else True);

   procedure Clear_Processes (M : in out Model_State) is
   begin
      M.Process_Total := 0;
   end Clear_Processes;

   procedure Add_Process (M : in out Model_State; Item : Process_Info) is
      Copy : Process_Info := Item;
      Slot : Natural;
   begin
      if M.Process_Total = Max_Processes then
         return;
      end if;
      Slot := Find_Zone_By_Domain (M, Copy.Domain_Word);
      if Slot = 0 then
         --  Unknown domain ID not yet in config/domain list: register synthetic label.
         Register_Zone
           (M,
            Domain_Word => Copy.Domain_Word,
            Label       => "Zone #" & Format_Unsigned (Copy.Domain_Word),
            Is_System   => Copy.Domain_Word = 0,
            Frozen      => False);
         Slot := Find_Zone_By_Domain (M, Copy.Domain_Word);
      end if;
      Copy.Zone_Slot := Slot;
      M.Process_Total := M.Process_Total + 1;
      M.Processes (M.Process_Total) := Copy;
   end Add_Process;

   function Is_Service (P : Process_Info) return Boolean is
      N  : constant String := Process_Name (P);
      Id : constant String := Process_Identity (P);
   begin
      return Ends_With (N, ".svc")
        or else Ends_With (Id, ".svc")
        or else Contains_CI (Id, "service")
        or else N = "procmgr" or else N = "devmgr" or else N = "desktop"
        or else N = "filesystem" or else N = "netstack" or else N = "logstore"
        or else N = "config" or else N = "metricsvc" or else N = "clock"
        or else N = "mixer" or else N = "secrets" or else N = "power"
        or else N = "intel-gpu" or else N = "virtio-gpu" or else N = "nvme"
        or else N = "xhci" or else N = "tls" or else N = "wifi";
   end Is_Service;

   function Is_App (P : Process_Info) return Boolean is
     (not Is_Service (P));

   function Matches_Filter (M : Model_State; P : Process_Info) return Boolean is
   begin
      case M.Category is
         when Cat_All        => null;
         when Cat_Apps       => if not Is_App (P) then return False; end if;
         when Cat_Services   => if not Is_Service (P) then return False; end if;
         when Cat_Components => if not P.Is_Component then return False; end if;
         when Cat_Realtime   => if P.Sched_Class /= Sched_Realtime then return False; end if;
      end case;

      if M.Zone_Filter in 1 .. M.Zone_Total and then P.Zone_Slot /= M.Zone_Filter then
         return False;
      end if;

      if M.Filter_Len > 0 then
         declare
            Q : constant String := M.Filter_Text (1 .. M.Filter_Len);
         begin
            if not Contains_CI (Process_Name (P), Q)
              and then not Contains_CI (Process_Identity (P), Q)
              and then not Contains_CI (Zone_Label (M, P.Zone_Slot), Q)
              and then not Contains_CI (Format_Unsigned (P.Pid), Q)
              and then not (P.Is_Component and then Contains_CI (Component_Contract (P), Q))
            then
               return False;
            end if;
         end;
      end if;
      return True;
   end Matches_Filter;

   function Uptime_Ms (Now_Ms, Started_Ms : Unsigned_64) return Unsigned_64 is
     (if Started_Ms = 0 or else Now_Ms <= Started_Ms then 0 else Now_Ms - Started_Ms);

   function Compare_Processes
     (M : Model_State; Left, Right : Process_Info) return Integer
   is
      function Cmp_U64 (A, B : Unsigned_64) return Integer is
        (if A < B then -1 elsif A > B then 1 else 0);
      function Cmp_Opt_U64 (AK : Boolean; AV : Unsigned_64; BK : Boolean; BV : Unsigned_64) return Integer is
      begin
         if AK and then not BK then
            return 1;
         elsif not AK and then BK then
            return -1;
         elsif not AK and then not BK then
            return 0;
         else
            return Cmp_U64 (AV, BV);
         end if;
      end Cmp_Opt_U64;
      Result : Integer := 0;
   begin
      case M.Sort_Column is
         when Col_Name     => Result := Compare_CI (Process_Name (Left), Process_Name (Right));
         when Col_PID      => Result := Cmp_U64 (Left.Pid, Right.Pid);
         when Col_Zone     => Result := Compare_CI (Zone_Label (M, Left.Zone_Slot), Zone_Label (M, Right.Zone_Slot));
         when Col_State    => Result := Cmp_U64 (Process_State'Pos (Left.State), Process_State'Pos (Right.State));
         when Col_Class    => Result := Cmp_U64 (Sched_Kind'Pos (Left.Sched_Class), Sched_Kind'Pos (Right.Sched_Class));
         when Col_Memory   => Result := Cmp_U64 (Unsigned_64 (Left.Frames), Unsigned_64 (Right.Frames));
         when Col_Latency  => Result := Cmp_Opt_U64 (Left.Latency_Known, Left.Latency_Us, Right.Latency_Known, Right.Latency_Us);
         when Col_Uptime   =>
            Result := Cmp_U64 (Uptime_Ms (M.Summary.Now_Ms, Left.Started_Ms),
                               Uptime_Ms (M.Summary.Now_Ms, Right.Started_Ms));
         when Col_CPU_Core => Result := Cmp_U64 (Unsigned_64 (Left.CPU_Core), Unsigned_64 (Right.CPU_Core));
         when Col_Launcher => Result := Cmp_U64 (Left.Launcher_Pid, Right.Launcher_Pid);
         when Col_CPU_Pct  => Result := Cmp_Opt_U64 (Left.CPU_Pct_Known, Unsigned_64 (Left.CPU_Permille),
                                                     Right.CPU_Pct_Known, Unsigned_64 (Right.CPU_Permille));
         when Col_Power    => Result := Cmp_Opt_U64 (Left.Power_Known, Left.Power_Mw, Right.Power_Known, Right.Power_Mw);
         when Col_GPU      => Result := Cmp_Opt_U64 (Left.GPU_Pct_Known, Unsigned_64 (Left.GPU_Permille),
                                                     Right.GPU_Pct_Known, Unsigned_64 (Right.GPU_Permille));
         when Col_IO_Lat   => Result := Cmp_Opt_U64 (Left.IO_Lat_Known, Left.IO_Lat_Us, Right.IO_Lat_Known, Right.IO_Lat_Us);
      end case;

      if not M.Sort_Ascending then
         Result := -Result;
      end if;

      --  Stable deterministic tie-breaker by PID ascending.
      if Result = 0 then
         Result := Cmp_U64 (Left.Pid, Right.Pid);
      end if;
      return Result;
   end Compare_Processes;

   procedure Rebuild_View (M : in out Model_State) is
      Running      : Process_Count := 0;
      Total_Frames : Unsigned_64 := 0;
      Active_Zones : Zone_Count := 0;
      Count        : Process_Count := 0;
   begin
      for Z in 1 .. M.Zone_Total loop
         M.Zones (Z).Process_Count := 0;
      end loop;

      for I in 1 .. M.Process_Total loop
         declare
            P : Process_Info renames M.Processes (I);
         begin
            if P.State = State_Running then
               Running := Running + 1;
            end if;
            Total_Frames := Total_Frames + Unsigned_64 (P.Frames);
            if P.Zone_Slot in 1 .. M.Zone_Total then
               M.Zones (P.Zone_Slot).Process_Count :=
                 M.Zones (P.Zone_Slot).Process_Count + 1;
            end if;
            if Matches_Filter (M, P) then
               Count := Count + 1;
               M.Visible (Count) := I;
            end if;
         end;
      end loop;

      for Z in 1 .. M.Zone_Total loop
         if M.Zones (Z).Process_Count > 0 then
            Active_Zones := Active_Zones + 1;
         end if;
      end loop;

      M.Summary.Total_Processes := M.Process_Total;
      M.Summary.Running_Count := Running;
      M.Summary.Total_Frames := Total_Frames;
      M.Summary.Active_Zones := Active_Zones;
      M.Visible_Count := Count;

      --  Insertion sort over Visible (fast, zero-alloc, <= 256 elements).
      for I in 2 .. Count loop
         declare
            Key : constant Process_Index := M.Visible (I);
            J   : Natural := I - 1;
         begin
            while J >= 1
              and then Compare_Processes (M, M.Processes (Key), M.Processes (M.Visible (J))) < 0
            loop
               M.Visible (J + 1) := M.Visible (J);
               J := J - 1;
            end loop;
            M.Visible (J + 1) := Key;
         end;
      end loop;

      --  Preserve selection by PID across refreshes.
      M.Selected_Row := 0;
      if Count > 0 then
         if M.Selected_Pid /= 0 then
            for Row in 1 .. Count loop
               if M.Processes (M.Visible (Row)).Pid = M.Selected_Pid then
                  M.Selected_Row := Row;
                  exit;
               end if;
            end loop;
         end if;
         if M.Selected_Row = 0 then
            M.Selected_Row := 1;
            M.Selected_Pid := M.Processes (M.Visible (1)).Pid;
         end if;
      else
         M.Selected_Pid := 0;
      end if;
   end Rebuild_View;

   procedure Set_Filter (M : in out Model_State; Text : String) is
      Len : constant Natural := Natural'Min (Text'Length, Max_Filter_Len);
   begin
      M.Filter_Text := [others => ' '];
      if Len > 0 then
         M.Filter_Text (1 .. Len) := Text (Text'First .. Text'First + Len - 1);
      end if;
      M.Filter_Len := Len;
      Rebuild_View (M);
   end Set_Filter;

   procedure Set_Category (M : in out Model_State; Cat : Category_Filter) is
   begin
      M.Category := Cat;
      Rebuild_View (M);
   end Set_Category;

   procedure Set_Zone_Filter (M : in out Model_State; Zone_Slot : Natural) is
   begin
      if Zone_Slot <= M.Zone_Total then
         M.Zone_Filter := Zone_Slot;
      else
         M.Zone_Filter := 0;
      end if;
      Rebuild_View (M);
   end Set_Zone_Filter;

   procedure Set_Preset (M : in out Model_State; P : Column_Preset) is
   begin
      M.Preset := P;
      M.Columns := Preset_Columns (P);
   end Set_Preset;

   procedure Set_Visible_Columns (M : in out Model_State; Cols : Visible_Column_List) is
   begin
      M.Columns := Cols;
      M.Columns (1) := Col_Name; -- Keep Name pinned in column 1.
   end Set_Visible_Columns;

   procedure Sort_By_Visible_Column (M : in out Model_State; Vis_Col : Visible_Column_Index) is
      Col : constant Column_Kind := M.Columns (Vis_Col);
   begin
      if M.Sort_Column = Col then
         M.Sort_Ascending := not M.Sort_Ascending;
      else
         M.Sort_Column := Col;
         --  Numeric resource columns sort descending first; text ascending.
         M.Sort_Ascending :=
           Col in Col_Name | Col_PID | Col_Zone | Col_State | Col_Class | Col_CPU_Core | Col_Launcher;
      end if;
      Rebuild_View (M);
   end Sort_By_Visible_Column;

   procedure Set_Sort (M : in out Model_State; Col : Column_Kind; Ascending : Boolean) is
   begin
      M.Sort_Column := Col;
      M.Sort_Ascending := Ascending;
      Rebuild_View (M);
   end Set_Sort;

   procedure Select_Row (M : in out Model_State; Row : Process_Count) is
   begin
      if Row in 1 .. M.Visible_Count then
         M.Selected_Row := Row;
         M.Selected_Pid := M.Processes (M.Visible (Row)).Pid;
      elsif M.Visible_Count = 0 then
         M.Selected_Row := 0;
         M.Selected_Pid := 0;
      end if;
   end Select_Row;

   procedure Select_By_Pid (M : in out Model_State; Pid : Unsigned_64) is
   begin
      M.Selected_Pid := Pid;
      for Row in 1 .. M.Visible_Count loop
         if M.Processes (M.Visible (Row)).Pid = Pid then
            M.Selected_Row := Row;
            return;
         end if;
      end loop;
   end Select_By_Pid;

   procedure Move_Selection (M : in out Model_State; Delta_Rows : Integer) is
      Next_Row : Integer;
   begin
      if M.Visible_Count = 0 then
         return;
      end if;
      if M.Selected_Row = 0 then
         Select_Row (M, 1);
         return;
      end if;
      Next_Row := Integer (M.Selected_Row) + Delta_Rows;
      if Next_Row < 1 then
         Next_Row := 1;
      elsif Next_Row > Integer (M.Visible_Count) then
         Next_Row := Integer (M.Visible_Count);
      end if;
      Select_Row (M, Process_Count (Next_Row));
   end Move_Selection;

   function Selected_Process (M : Model_State) return Process_Info is
     (M.Processes (M.Visible (M.Selected_Row)));

   function Process_At_Row (M : Model_State; Row : Process_Index) return Process_Info is
     (M.Processes (M.Visible (Row)));

   function State_From_Kernel_Byte (Code : Unsigned_8) return Process_State is
   begin
      --  Kernel ProcessState: INVALID=0, READY=1, RUNNING=2, ...
      case Code is
         when 1  => return State_Ready;
         when 2  => return State_Running;
         when 3  => return State_Sleeping;
         when 4  => return State_Waiting;
         when 5  => return State_Waiting_Event;
         when 6  => return State_Sending;
         when 7  => return State_Receiving;
         when 8  => return State_Waiting_Reply;
         when 9  => return State_Waiting_Completion;
         when 10 => return State_Suspended;
         when 11 => return State_Futex_Waiting;
         when 12 => return State_Vm_Halted;
         when others => return State_Unknown;
      end case;
   end State_From_Kernel_Byte;

   function Sched_From_Kernel_Byte (Code : Unsigned_8) return Sched_Kind is
   begin
      case Code is
         when 1 => return Sched_Idle;
         when 2 => return Sched_Background;
         when 3 => return Sched_Normal;
         when 4 => return Sched_Realtime;
         when others => return Sched_Unknown;
      end case;
   end Sched_From_Kernel_Byte;

   function Column_Title (Col : Column_Kind) return String is
     (case Col is
        when Col_Name     => "Name",
        when Col_PID      => "PID",
        when Col_Zone     => "Zone",
        when Col_State    => "State",
        when Col_Class    => "Class",
        when Col_Memory   => "Memory",
        when Col_Latency  => "Latency",
        when Col_Uptime   => "Uptime",
        when Col_CPU_Core => "CPU",
        when Col_Launcher => "Parent",
        when Col_CPU_Pct  => "CPU %",
        when Col_Power    => "Power",
        when Col_GPU      => "GPU %",
        when Col_IO_Lat   => "I/O Lat");

   function Column_Right_Aligned (Col : Column_Kind) return Boolean is
     (Col in Col_PID | Col_Memory | Col_Latency | Col_Uptime |
             Col_Launcher | Col_CPU_Pct | Col_Power | Col_GPU | Col_IO_Lat);

   function Column_Default_Width (Col : Column_Kind) return Natural is
     (case Col is
        when Col_Name     => 156,
        when Col_PID      => 54,
        when Col_Zone     => 84,
        when Col_State    => 82,
        when Col_Class    => 68,
        when Col_Memory   => 92,
        when Col_Latency  => 82,
        when Col_Uptime   => 84,
        when Col_CPU_Core => 54,
        when Col_Launcher => 62,
        when Col_CPU_Pct  => 68,
        when Col_Power    => 76,
        when Col_GPU      => 68,
        when Col_IO_Lat   => 80);

   function Column_Min_Width (Col : Column_Kind) return Natural is
     (case Col is
        when Col_Name     => 96,
        when Col_PID      => 44,
        when Col_CPU_Core => 44,
        when others       => 56);

   function Process_Name (P : Process_Info) return String is
     (if P.Name_Len > 0 then P.Name (1 .. P.Name_Len) else "(unnamed)");

   function Process_Identity (P : Process_Info) return String is
     (if P.Identity_Len > 0 then P.Identity (1 .. P.Identity_Len) else "(none)");

   function State_Label (S : Process_State) return String is
     (case S is
        when State_Ready              => "Ready",
        when State_Running            => "Running",
        when State_Sleeping           => "Sleeping",
        when State_Waiting            => "Waiting",
        when State_Waiting_Event      => "Wait Evt",
        when State_Sending            => "Sending",
        when State_Receiving          => "Recv",
        when State_Waiting_Reply      => "Wait IPC",
        when State_Waiting_Completion => "Wait IO",
        when State_Suspended          => "Frozen",
        when State_Futex_Waiting      => "Futex",
        when State_Vm_Halted          => "VM Halt",
        when State_Unknown            => "Unknown");

   function Sched_Label (S : Sched_Kind) return String is
     (case S is
        when Sched_Idle       => "Idle",
        when Sched_Background => "Bg",
        when Sched_Normal     => "Normal",
        when Sched_Realtime   => "RT",
        when Sched_Unknown    => "?");

   function Format_Unsigned (V : Unsigned_64) return String is
      Img : constant String := Unsigned_64'Image (V);
   begin
      if Img'Length > 0 and then Img (Img'First) = ' ' then
         return Img (Img'First + 1 .. Img'Last);
      end if;
      return Img;
   end Format_Unsigned;

   function Two_Digit (N : Unsigned_64) return String is
      D : constant Unsigned_64 := N mod 100;
      Hi : constant Character := Character'Val (Character'Pos ('0') + Natural (D / 10));
      Lo : constant Character := Character'Val (Character'Pos ('0') + Natural (D mod 10));
   begin
      return [1 => Hi, 2 => Lo];
   end Two_Digit;

   function Format_Tenths (Whole, Tenths : Unsigned_64; Suffix : String) return String is
      T : constant Character := Character'Val (Character'Pos ('0') + Natural (Tenths mod 10));
   begin
      return Format_Unsigned (Whole) & "." & T & Suffix;
   end Format_Tenths;

   function Format_Memory_Frames (Frames : Unsigned_32) return String is
      KiB : constant Unsigned_64 := Unsigned_64 (Frames) * 4;
   begin
      if KiB >= 1_048_576 then
         declare
            Tenths : constant Unsigned_64 := (KiB * 10) / 1_048_576;
         begin
            return Format_Tenths (Tenths / 10, Tenths mod 10, " GiB");
         end;
      elsif KiB >= 1_024 then
         declare
            Tenths : constant Unsigned_64 := (KiB * 10) / 1_024;
         begin
            return Format_Tenths (Tenths / 10, Tenths mod 10, " MiB");
         end;
      else
         return Format_Unsigned (KiB) & " KiB";
      end if;
   end Format_Memory_Frames;

   function Format_Memory_MiB (Total_Frames : Unsigned_64) return String is
      MiB : constant Unsigned_64 := (Total_Frames * 4) / 1_024;
   begin
      if MiB >= 1_024 then
         declare
            Tenths : constant Unsigned_64 := (MiB * 10) / 1_024;
         begin
            return Format_Tenths (Tenths / 10, Tenths mod 10, " GiB");
         end;
      end if;
      return Format_Unsigned (MiB) & " MiB";
   end Format_Memory_MiB;

   function Format_Latency (Known : Boolean; Us : Unsigned_64) return String is
   begin
      if not Known then
         return "-";
      elsif Us >= 1_000_000 then
         declare
            Tenths : constant Unsigned_64 := Us / 100_000;
         begin
            return Format_Tenths (Tenths / 10, Tenths mod 10, " s");
         end;
      elsif Us >= 1_000 then
         declare
            Tenths : constant Unsigned_64 := Us / 100;
         begin
            return Format_Tenths (Tenths / 10, Tenths mod 10, " ms");
         end;
      else
         return Format_Unsigned (Us) & " us";
      end if;
   end Format_Latency;

   function Format_Uptime (Now_Ms, Started_Ms : Unsigned_64) return String is
      Elapsed_Sec : constant Unsigned_64 := Uptime_Ms (Now_Ms, Started_Ms) / 1_000;
      Hours       : constant Unsigned_64 := Elapsed_Sec / 3_600;
      Minutes     : constant Unsigned_64 := (Elapsed_Sec / 60) mod 60;
      Seconds     : constant Unsigned_64 := Elapsed_Sec mod 60;
   begin
      if Started_Ms = 0 then
         return "-";
      end if;
      if Hours >= 100 then
         return Format_Unsigned (Hours) & ":" & Two_Digit (Minutes) & ":" & Two_Digit (Seconds);
      end if;
      return Two_Digit (Hours) & ":" & Two_Digit (Minutes) & ":" & Two_Digit (Seconds);
   end Format_Uptime;

   function Format_Power_Summary (S : System_Summary) return String is
   begin
      if S.Power_Known then
         declare
            Tenths_W : constant Unsigned_64 := (S.Power_Mw + 50) / 100;
         begin
            return Format_Tenths (Tenths_W / 10, Tenths_W mod 10, " W");
         end;
      elsif S.On_AC then
         return "AC";
      elsif S.Battery_Known then
         return Format_Unsigned (Unsigned_64 (S.Battery_Permille / 10)) & "%";
      else
         return "N/A";
      end if;
   end Format_Power_Summary;

   function Format_Permille_Pct (Known : Boolean; PM : Natural) return String is
   begin
      if not Known then
         return "-";
      end if;
      return Format_Tenths (Unsigned_64 (PM / 10), Unsigned_64 (PM mod 10), "%");
   end Format_Permille_Pct;

   function Cell_Text (M : Model_State; P : Process_Info; Col : Column_Kind) return String is
   begin
      case Col is
         when Col_Name     => return Process_Name (P);
         when Col_PID      => return Format_Unsigned (P.Pid);
         when Col_Zone     => return Zone_Label (M, P.Zone_Slot);
         when Col_State    =>
            return (if M.Category = Cat_Components and then P.Is_Component
                    then Component_Mode_Label (P)
                    else State_Label (P.State));
         when Col_Class    => return Sched_Label (P.Sched_Class);
         when Col_Memory   => return Format_Memory_Frames (P.Frames);
         when Col_Latency  => return Format_Latency (P.Latency_Known, P.Latency_Us);
         when Col_Uptime   => return Format_Uptime (M.Summary.Now_Ms, P.Started_Ms);
         when Col_CPU_Core => return "C" & Format_Unsigned (Unsigned_64 (P.CPU_Core));
         when Col_Launcher =>
            return (if P.Launcher_Pid = 0 then "-" else Format_Unsigned (P.Launcher_Pid));
         when Col_CPU_Pct  => return Format_Permille_Pct (P.CPU_Pct_Known, P.CPU_Permille);
         when Col_Power    =>
            if not P.Power_Known then
               return "-";
            end if;
            return Format_Tenths ((P.Power_Mw + 50) / 1_000, ((P.Power_Mw + 50) / 100) mod 10, " W");
         when Col_GPU      => return Format_Permille_Pct (P.GPU_Pct_Known, P.GPU_Permille);
         when Col_IO_Lat   => return Format_Latency (P.IO_Lat_Known, P.IO_Lat_Us);
      end case;
   end Cell_Text;

   function Launcher_Display (M : Model_State; Launcher_Pid : Unsigned_64) return String is
   begin
      if Launcher_Pid = 0 then
         return "kernel / boot";
      end if;
      for I in 1 .. M.Process_Total loop
         if M.Processes (I).Pid = Launcher_Pid then
            return Format_Unsigned (Launcher_Pid) & " (" & Process_Name (M.Processes (I)) & ")";
         end if;
      end loop;
      return Format_Unsigned (Launcher_Pid);
   end Launcher_Display;

   function Format_Process_Clipboard (M : Model_State; P : Process_Info) return String is
      NL : constant Character := ASCII.LF;
   begin
      return
        "Process: " & Process_Name (P) & NL &
        "Identity: " & Process_Identity (P) & NL &
        "PID: " & Format_Unsigned (P.Pid) & NL &
        "Launcher: " & Launcher_Display (M, P.Launcher_Pid) & NL &
        "Trust Zone: " & Zone_Label (M, P.Zone_Slot) &
        " (#" & Format_Unsigned (P.Domain_Word) & ")" & NL &
        "State: " & State_Label (P.State) & NL &
        "Class: " & Sched_Label (P.Sched_Class) & NL &
        "CPU Core: C" & Format_Unsigned (Unsigned_64 (P.CPU_Core)) & NL &
        "Memory: " & Format_Memory_Frames (P.Frames) &
        " (" & Format_Unsigned (Unsigned_64 (P.Frames)) & " pages)" & NL &
        "Latency (p95): " & Format_Latency (P.Latency_Known, P.Latency_Us) & NL &
        "Uptime: " & Format_Uptime (M.Summary.Now_Ms, P.Started_Ms) & NL;
   end Format_Process_Clipboard;

   procedure Set_Name (P : in out Process_Info; Text : String) is
      Len : constant Natural := Natural'Min (Text'Length, Max_Name_Len);
   begin
      P.Name := [others => ' '];
      if Len > 0 then
         P.Name (1 .. Len) := Text (Text'First .. Text'First + Len - 1);
      end if;
      P.Name_Len := Len;
   end Set_Name;

   procedure Set_Identity (P : in out Process_Info; Text : String) is
      Len : constant Natural := Natural'Min (Text'Length, Max_Identity_Len);
   begin
      P.Identity := [others => ' '];
      if Len > 0 then
         P.Identity (1 .. Len) := Text (Text'First .. Text'First + Len - 1);
      end if;
      P.Identity_Len := Len;
   end Set_Identity;

   procedure Set_Component_Contract (P : in out Process_Info; Text : String) is
      Len : constant Natural := Natural'Min (Text'Length, Max_Identity_Len);
   begin
      P.Comp_Contract := [others => ' '];
      if Len > 0 then
         P.Comp_Contract (1 .. Len) := Text (Text'First .. Text'First + Len - 1);
      end if;
      P.Comp_Contract_Len := Len;
   end Set_Component_Contract;

   function Component_Contract (P : Process_Info) return String is
     (if P.Comp_Contract_Len > 0 then P.Comp_Contract (1 .. P.Comp_Contract_Len) else "-");

   function Component_Mode_Label (P : Process_Info) return String is
   begin
      if P.Comp_Activation = 2 then
         return "Per-Caller";
      end if;
      case P.Comp_State_Code is
         when 1      => return "Spawning";
         when 2      => return "Headless";
         when 3      => return "GUI-Promoted";
         when 4      => return "Draining";
         when others => return "On-Demand";
      end case;
   end Component_Mode_Label;

   function Component_Purity_Label (P : Process_Info) return String is
   begin
      case P.Comp_Purity is
         when 0 => return "Pure Worker (Zero-Cap)";
         when 1 => return "Domain Local";
         when 2 =>
            return (if P.Comp_Strip_Net
                    then "Read-Only Feed (Offline)"
                    else "Read-Only Feed");
         when 3 => return "Parameterized Proxy";
         when others => return "Unknown";
      end case;
   end Component_Purity_Label;

   function Format_Idle_Remaining (Rem_Ms : Unsigned_64; State_Code : Unsigned_8) return String is
      Secs : constant Unsigned_64 := (Rem_Ms + 999) / 1_000;
   begin
      if State_Code = 3 then
         return "Active GUI (held)";
      elsif Rem_Ms = 0 then
         return (if State_Code = 4 then "Reaping..." else "Active (client bound)");
      else
         return Format_Unsigned (Secs) & "s remaining";
      end if;
   end Format_Idle_Remaining;

   procedure Add_Metric_Series
     (P         : in out Process_Info;
      Name      : String;
      Value_Us  : Unsigned_64;
      Is_Micros : Boolean := True;
      Count_Val : Unsigned_64 := 0)
   is
      Len : constant Natural := Natural'Min (Name'Length, Max_Series_Name);
   begin
      if P.Series_Count = Max_Metric_Series then
         return;
      end if;
      P.Series_Count := P.Series_Count + 1;
      P.Series (P.Series_Count).Name := [others => ' '];
      if Len > 0 then
         P.Series (P.Series_Count).Name (1 .. Len) :=
           Name (Name'First .. Name'First + Len - 1);
      end if;
      P.Series (P.Series_Count).Name_Len := Len;
      P.Series (P.Series_Count).Value_Us := Value_Us;
      P.Series (P.Series_Count).Is_Micros := Is_Micros;
      P.Series (P.Series_Count).Count_Val := Count_Val;
   end Add_Metric_Series;

end Tasks_Model;
