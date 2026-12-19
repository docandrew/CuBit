------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Tasks_CCL: CCL RPC operations and snapshot outlet codec.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Tasks_CCL is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Same_CI (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower (A (A'First + I)) /= To_Lower (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Same_CI;

   function Trim (Text : String) return String is
      First : Natural := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then (Text (First) = ' ' or else Text (First) = ASCII.HT) loop
         First := First + 1;
      end loop;
      while Last >= First and then (Text (Last) = ' ' or else Text (Last) = ASCII.HT) loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return Text (First .. Last);
   end Trim;

   procedure Append (Buf : in out String; Len : in out Natural; Text : String) is
      Avail : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      Take  : constant Natural := Natural'Min (Avail, Text'Length);
   begin
      if Take > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append;

   procedure Append_Quoted (Buf : in out String; Len : in out Natural; Text : String) is
   begin
      Append (Buf, Len, """");
      for Ch of Text loop
         if Ch = '"' or else Ch = '\' then
            Append (Buf, Len, "\");
         end if;
         if Ch >= ' ' and then Ch <= '~' then
            Append (Buf, Len, [1 => Ch]);
         end if;
      end loop;
      Append (Buf, Len, """");
   end Append_Quoted;

   procedure Parse_U64 (Text : String; Value : out Unsigned_64; OK : out Boolean) is
      T   : constant String := Trim (Text);
      Acc : Unsigned_64 := 0;
   begin
      Value := 0;
      OK := False;
      if T'Length = 0 or else T'Length > 19 then
         return;
      end if;
      for Ch of T loop
         if Ch not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      Value := Acc;
      OK := True;
   end Parse_U64;

   function Parse_Op (Name : String) return RPC_Op is
      T : constant String := Trim (Name);
   begin
      if Same_CI (T, "list") or else Same_CI (T, "tasks.list") then
         return Op_List;
      elsif Same_CI (T, "inspect") or else Same_CI (T, "tasks.inspect") then
         return Op_Inspect;
      elsif Same_CI (T, "filter") or else Same_CI (T, "tasks.filter") then
         return Op_Filter;
      elsif Same_CI (T, "zone") or else Same_CI (T, "tasks.zone") then
         return Op_Zone;
      elsif Same_CI (T, "category") or else Same_CI (T, "tasks.category") then
         return Op_Category;
      elsif Same_CI (T, "sort") or else Same_CI (T, "tasks.sort") then
         return Op_Sort;
      elsif Same_CI (T, "preset") or else Same_CI (T, "columns")
        or else Same_CI (T, "tasks.preset") or else Same_CI (T, "tasks.columns")
      then
         return Op_Preset;
      elsif Same_CI (T, "select") or else Same_CI (T, "tasks.select") then
         return Op_Select;
      elsif Same_CI (T, "pause") or else Same_CI (T, "tasks.pause") then
         return Op_Pause;
      elsif Same_CI (T, "freeze-zone") or else Same_CI (T, "tasks.freeze-zone") then
         return Op_Freeze_Zone;
      elsif Same_CI (T, "thaw-zone") or else Same_CI (T, "tasks.thaw-zone") then
         return Op_Thaw_Zone;
      end if;
      return Op_Unknown;
   end Parse_Op;

   procedure Append_Process_CCL
     (Model : M.Model_State;
      P     : M.Process_Info;
      Buf   : in out String;
      Len   : in out Natural)
   is
   begin
      Append (Buf, Len, "(Process pid => ");
      Append (Buf, Len, M.Format_Unsigned (P.Pid));
      Append (Buf, Len, " name => ");
      Append_Quoted (Buf, Len, M.Process_Name (P));
      Append (Buf, Len, " identity => ");
      Append_Quoted (Buf, Len, M.Process_Identity (P));
      Append (Buf, Len, " zone => ");
      Append_Quoted (Buf, Len, M.Zone_Label (Model, P.Zone_Slot));
      Append (Buf, Len, " state => ");
      Append_Quoted (Buf, Len, M.State_Label (P.State));
      Append (Buf, Len, " class => ");
      Append_Quoted (Buf, Len, M.Sched_Label (P.Sched_Class));
      Append (Buf, Len, " frames => ");
      Append (Buf, Len, M.Format_Unsigned (Unsigned_64 (P.Frames)));
      Append (Buf, Len, " latency_us => ");
      Append (Buf, Len, (if P.Latency_Known then M.Format_Unsigned (P.Latency_Us) else "-1"));
      Append (Buf, Len, ")");
   end Append_Process_CCL;

   function Parse_Column (Name : String; Col : out M.Column_Kind) return Boolean is
   begin
      if Same_CI (Name, "name") then Col := M.Col_Name; return True;
      elsif Same_CI (Name, "pid") then Col := M.Col_PID; return True;
      elsif Same_CI (Name, "zone") then Col := M.Col_Zone; return True;
      elsif Same_CI (Name, "state") then Col := M.Col_State; return True;
      elsif Same_CI (Name, "class") then Col := M.Col_Class; return True;
      elsif Same_CI (Name, "memory") or else Same_CI (Name, "mem") then Col := M.Col_Memory; return True;
      elsif Same_CI (Name, "latency") or else Same_CI (Name, "lat") then Col := M.Col_Latency; return True;
      elsif Same_CI (Name, "uptime") then Col := M.Col_Uptime; return True;
      elsif Same_CI (Name, "cpu") or else Same_CI (Name, "core") then Col := M.Col_CPU_Core; return True;
      elsif Same_CI (Name, "launcher") or else Same_CI (Name, "parent") then Col := M.Col_Launcher; return True;
      elsif Same_CI (Name, "cpu_pct") then Col := M.Col_CPU_Pct; return True;
      elsif Same_CI (Name, "power") then Col := M.Col_Power; return True;
      elsif Same_CI (Name, "gpu") then Col := M.Col_GPU; return True;
      elsif Same_CI (Name, "io_lat") then Col := M.Col_IO_Lat; return True;
      end if;
      Col := M.Col_Memory;
      return False;
   end Parse_Column;

   procedure Dispatch
     (Model : in out M.Model_State;
      Op    : RPC_Op;
      Arg   : String;
      Reply : out RPC_Reply)
   is
      T : constant String := Trim (Arg);
   begin
      Reply := (others => <>);
      case Op is
         when Op_List =>
            Append (Reply.Body_Text, Reply.Body_Len, "[");
            for Row in 1 .. Model.Visible_Count loop
               if Row > 1 then
                  Append (Reply.Body_Text, Reply.Body_Len, " ");
               end if;
               Append_Process_CCL (Model, M.Process_At_Row (Model, Row), Reply.Body_Text, Reply.Body_Len);
               exit when Reply.Body_Len + 220 >= Max_Reply_Bytes;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "]");
            Reply.OK := True;

         when Op_Inspect =>
            declare
               Pid   : Unsigned_64;
               Valid : Boolean;
            begin
               Parse_U64 (T, Pid, Valid);
               if not Valid then
                  if M.Has_Selection (Model) then
                     Append_Process_CCL (Model, M.Selected_Process (Model), Reply.Body_Text, Reply.Body_Len);
                     Reply.OK := True;
                  else
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""no selection"")");
                  end if;
                  return;
               end if;
               for I in 1 .. Model.Process_Total loop
                  if Model.Processes (I).Pid = Pid then
                     Append_Process_CCL (Model, Model.Processes (I), Reply.Body_Text, Reply.Body_Len);
                     Reply.OK := True;
                     return;
                  end if;
               end loop;
               Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""pid not found"")");
            end;

         when Op_Filter =>
            M.Set_Filter (Model, T);
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok visible => " & M.Format_Unsigned (Unsigned_64 (Model.Visible_Count)) & ")");

         when Op_Zone =>
            if T'Length = 0 or else Same_CI (T, "all") then
               M.Set_Zone_Filter (Model, 0);
               Reply.OK := True;
               Reply.Changed_UI := True;
               Append (Reply.Body_Text, Reply.Body_Len, "(Ok zone => ""All"")");
               return;
            end if;
            for Z in 1 .. Model.Zone_Total loop
               if Same_CI (M.Zone_Label (Model, Z), T) then
                  M.Set_Zone_Filter (Model, Z);
                  Reply.OK := True;
                  Reply.Changed_UI := True;
                  Append (Reply.Body_Text, Reply.Body_Len,
                          "(Ok zone => """ & M.Zone_Label (Model, Z) & """)");
                  return;
               end if;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown zone"")");

         when Op_Category =>
            if Same_CI (T, "all") then
               M.Set_Category (Model, M.Cat_All);
            elsif Same_CI (T, "apps") then
               M.Set_Category (Model, M.Cat_Apps);
            elsif Same_CI (T, "services") then
               M.Set_Category (Model, M.Cat_Services);
            elsif Same_CI (T, "realtime") or else Same_CI (T, "rt") then
               M.Set_Category (Model, M.Cat_Realtime);
            else
               Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown category"")");
               return;
            end if;
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok visible => " & M.Format_Unsigned (Unsigned_64 (Model.Visible_Count)) & ")");

         when Op_Sort =>
            declare
               Space : Natural := 0;
               Col   : M.Column_Kind;
               Asc   : Boolean := False;
            begin
               for I in T'Range loop
                  if T (I) = ' ' then
                     Space := I;
                     exit;
                  end if;
               end loop;
               declare
                  Col_Str : constant String := (if Space > 0 then T (T'First .. Space - 1) else T);
                  Dir_Str : constant String := (if Space > 0 then Trim (T (Space + 1 .. T'Last)) else "");
               begin
                  if not Parse_Column (Col_Str, Col) then
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown column"")");
                     return;
                  end if;
                  if Dir_Str'Length = 0 then
                     Asc := Col in M.Col_Name | M.Col_PID | M.Col_Zone;
                  elsif Same_CI (Dir_Str, "asc") then
                     Asc := True;
                  elsif Same_CI (Dir_Str, "desc") then
                     Asc := False;
                  else
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected asc or desc"")");
                     return;
                  end if;
                  M.Set_Sort (Model, Col, Asc);
                  Reply.OK := True;
                  Reply.Changed_UI := True;
                  Append (Reply.Body_Text, Reply.Body_Len, "(Ok sorted => true)");
               end;
            end;

         when Op_Preset =>
            if Same_CI (T, "default") then
               M.Set_Preset (Model, M.Preset_Default);
            elsif Same_CI (T, "perf") or else Same_CI (T, "performance") then
               M.Set_Preset (Model, M.Preset_Performance);
            elsif Same_CI (T, "system") then
               M.Set_Preset (Model, M.Preset_System);
            elsif Same_CI (T, "telemetry") then
               M.Set_Preset (Model, M.Preset_Telemetry);
            else
               Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown preset"")");
               return;
            end if;
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len, "(Ok preset => """ & M.Preset_Name (Model.Preset) & """)");

         when Op_Select =>
            declare
               Pid   : Unsigned_64;
               Valid : Boolean;
            begin
               Parse_U64 (T, Pid, Valid);
               if not Valid then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""invalid pid"")");
                  return;
               end if;
               M.Select_By_Pid (Model, Pid);
               Reply.OK := M.Has_Selection (Model) and then M.Selected_Process (Model).Pid = Pid;
               Reply.Changed_UI := Reply.OK;
               if Reply.OK then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Ok selected => " & M.Format_Unsigned (Pid) & ")");
               else
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""pid not visible"")");
               end if;
            end;

         when Op_Pause =>
            if Same_CI (T, "true") or else Same_CI (T, "on") or else Same_CI (T, "1") then
               Model.Paused := True;
            elsif Same_CI (T, "false") or else Same_CI (T, "off") or else Same_CI (T, "0") then
               Model.Paused := False;
            elsif T'Length = 0 then
               Model.Paused := not Model.Paused;
            else
               Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected true or false"")");
               return;
            end if;
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok paused => " & (if Model.Paused then "true)" else "false)"));

         when Op_Freeze_Zone | Op_Thaw_Zone =>
            for Z in 1 .. Model.Zone_Total loop
               if Same_CI (M.Zone_Label (Model, Z), T) then
                  if Model.Zones (Z).Is_System then
                     Append (Reply.Body_Text, Reply.Body_Len,
                             "(Refused reason => ""system domain cannot be frozen"")");
                     return;
                  end if;
                  Reply.OK := True;
                  Reply.Target_Zone := Model.Zones (Z).Domain_Word;
                  Reply.Action :=
                    (if Op = Op_Freeze_Zone then Action_Freeze_Zone else Action_Thaw_Zone);
                  Append (Reply.Body_Text, Reply.Body_Len,
                          "(Accepted zone => """ & M.Zone_Label (Model, Z) & """)");
                  return;
               end if;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown zone"")");

         when Op_Unknown =>
            Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown operation"")");
      end case;
   end Dispatch;

   procedure Execute_Command
     (Model   : in out M.Model_State;
      Command : String;
      Reply   : out RPC_Reply)
   is
      T     : constant String := Trim (Command);
      Space : Natural := 0;
   begin
      for I in T'Range loop
         if T (I) = ' ' or else T (I) = ASCII.HT then
            Space := I;
            exit;
         end if;
      end loop;
      if Space = 0 then
         Dispatch (Model, Parse_Op (T), "", Reply);
      else
         Dispatch (Model, Parse_Op (T (T'First .. Space - 1)), T (Space + 1 .. T'Last), Reply);
      end if;
   end Execute_Command;

   procedure Format_Snapshot_Record
     (Model  : M.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
      S : M.System_Summary renames Model.Summary;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Append (Buffer, Length, "(Tasks_Snapshot processes => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (S.Total_Processes)));
      Append (Buffer, Length, " running => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (S.Running_Count)));
      Append (Buffer, Length, " visible => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (Model.Visible_Count)));
      Append (Buffer, Length, " cpu_pct => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (S.CPU_Busy_Percent)));
      Append (Buffer, Length, " memory_kib => ");
      Append (Buffer, Length, M.Format_Unsigned (S.Total_Frames * 4));
      Append (Buffer, Length, " power_mw => ");
      Append (Buffer, Length, (if S.Power_Known then M.Format_Unsigned (S.Power_Mw) else "-1"));
      Append (Buffer, Length, " zones => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (S.Active_Zones)));
      Append (Buffer, Length, " sample_us => ");
      Append (Buffer, Length, M.Format_Unsigned (S.Sample_Us));
      Append (Buffer, Length, " paused => ");
      Append (Buffer, Length, (if Model.Paused then "true)" else "false)"));
   end Format_Snapshot_Record;

end Tasks_CCL;
