package body CCL.Console_Prelude with SPARK_Mode => On is

   function Is_Space (C : Character) return Boolean is
     (C = ' ' or else C = ASCII.HT or else C = ASCII.CR or else C = ASCII.LF);

   function Trim (S : String) return String is
      First : Integer := S'First;
      Last  : Integer := S'Last;
   begin
      while First <= Last and then Is_Space (S (First)) loop
         First := First + 1;
      end loop;
      while Last >= First and then Is_Space (S (Last)) loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return S (First .. Last);
   end Trim;

   function Strip_Quotes (Raw : String) return String is
   begin
      if Raw'Length >= 2 and then Raw (Raw'First) = '"' and then Raw (Raw'Last) = '"' then
         return Raw (Raw'First + 1 .. Raw'Last - 1);
      end if;
      return Raw;
   end Strip_Quotes;

   function Quote (Raw : String) return String is
      Buf : String (1 .. Maximum_Output);
      Len : Natural := 0;

      procedure Put (C : Character) is
      begin
         if Len < Buf'Last then
            Len := Len + 1;
            Buf (Len) := C;
         end if;
      end Put;
   begin
      if Raw'Length >= 2 and then Raw (Raw'First) = '"' and then Raw (Raw'Last) = '"' then
         return Raw;
      end if;
      Put ('"');
      for C of Raw loop
         if C = '"' or else C = '\' then
            Put ('\');
         end if;
         Put (C);
      end loop;
      Put ('"');
      return Buf (1 .. Len);
   end Quote;

   function Base_Place (Has_Here : Boolean) return String is
     (if Has_Here then "here" else "(fs.home)");

   function Place_Expr (Raw : String; Has_Here : Boolean) return String is
      P    : constant String := Trim (Strip_Quotes (Raw));
      Base : constant String := Base_Place (Has_Here);
   begin
      if P'Length = 0 or else P = "." then
         return Base;
      elsif P = ".." then
         return "(fs.up " & Base & ")";
      end if;

      if P (P'First) = '@' then
         declare
            Stop  : Integer := P'Last;
            Slash : Natural := 0;
         begin
            while Stop > P'First and then P (Stop) = '/' loop
               Stop := Stop - 1;
            end loop;
            for I in P'First .. Stop loop
               if P (I) = '/' then
                  Slash := I;
                  exit;
               end if;
            end loop;
            if Slash = 0 then
               return "(Place root => " & Quote (P (P'First .. Stop)) & " path => """")";
            else
               return "(Place root => " & Quote (P (P'First .. Slash - 1)) &
                 " path => " & Quote (P (Slash + 1 .. Stop)) & ")";
            end if;
         end;
      end if;

      declare
         Acc     : String (1 .. Maximum_Output);
         Acc_Len : Natural := Base'Length;
         Pos     : Integer := P'First;
      begin
         if Acc_Len <= Acc'Last then
            Acc (1 .. Acc_Len) := Base;
         else
            return Base;
         end if;
         while Pos <= P'Last loop
            while Pos <= P'Last and then P (Pos) = '/' loop
               Pos := Pos + 1;
            end loop;
            exit when Pos > P'Last;
            declare
               Seg_Start : constant Integer := Pos;
               Seg_End   : Integer := Pos;
            begin
               while Seg_End <= P'Last and then P (Seg_End) /= '/' loop
                  Seg_End := Seg_End + 1;
               end loop;
               Pos := Seg_End;
               declare
                  Seg       : constant String := P (Seg_Start .. Seg_End - 1);
                  Next_Expr : constant String :=
                    (if Seg = "." then Acc (1 .. Acc_Len)
                     elsif Seg = ".." then "(fs.up " & Acc (1 .. Acc_Len) & ")"
                     else "(fs.enter (Child place => " & Acc (1 .. Acc_Len) &
                       " name => " & Quote (Seg) & "))");
               begin
                  if Next_Expr'Length <= Acc'Last then
                     Acc_Len := Next_Expr'Length;
                     Acc (1 .. Acc_Len) := Next_Expr;
                  else
                     return Acc (1 .. Acc_Len);
                  end if;
               end;
            end;
         end loop;
         return Acc (1 .. Acc_Len);
      end;
   end Place_Expr;

   function Child_Expr (Raw : String; Has_Here : Boolean) return String is
      P          : constant String := Trim (Strip_Quotes (Raw));
      Stop       : Integer := P'Last;
      Last_Slash : Natural := 0;
   begin
      while Stop > P'First and then P (Stop) = '/' loop
         Stop := Stop - 1;
      end loop;
      if Stop < P'First then
         return "(Child place => " & Base_Place (Has_Here) & " name => """")";
      end if;
      for I in P'First .. Stop loop
         if P (I) = '/' then
            Last_Slash := I;
         end if;
      end loop;
      if Last_Slash = 0 then
         return "(Child place => " & Base_Place (Has_Here) &
           " name => " & Quote (P (P'First .. Stop)) & ")";
      elsif Last_Slash = P'First then
         return "(Child place => " & Base_Place (Has_Here) &
           " name => " & Quote (P (Last_Slash + 1 .. Stop)) & ")";
      else
         return "(Child place => " & Place_Expr (P (P'First .. Last_Slash - 1), Has_Here) &
           " name => " & Quote (P (Last_Slash + 1 .. Stop)) & ")";
      end if;
   end Child_Expr;

   function Strip_Colon (Name : String) return String is
   begin
      if Name'Length > 1 and then Name (Name'First) = ':' then
         return Name (Name'First + 1 .. Name'Last);
      end if;
      return Name;
   end Strip_Colon;

   function Is_Alias (Name : String) return Boolean is
      V : constant String := Strip_Colon (Name);
   begin
      return V = "ls" or else V = "cd" or else V = "pwd" or else V = "cat"
        or else V = "places"
        or else V = "ps" or else V = "logs" or else V = "metrics"
        or else V = "zones" or else V = "authority"
        or else V = "trust" or else V = "signers" or else V = "signer"
        or else V = "dns" or else V = "wifi" or else V = "power"
        or else V = "gpu" or else V = "time" or else V = "build"
        or else V = "ccl-build" or else V = "run"
        or else V = "generations" or else V = "snapshots" or else V = "snapshot-status"
        or else V = "snapshot-show" or else V = "snapshot-diff"
        or else V = "storehouse" or else V = "confirm" or else V = "rollback"
        or else V = "activate" or else V = "wc" or else V = "wc-text" or else V = "sysinfo"
        or else V = "lines" or else V = "head" or else V = "tail"
        or else V = "grep" or else V = "count" or else V = "promote"
        or else Name = "fs.list" or else Name = "fs.read";
   end Is_Alias;

   procedure Emit
     (Text    : String;
      Result  : out String;
      Length  : out Natural;
      Matched : out Boolean)
   is
      Kept : constant Natural := Natural'Min (Text'Length, Result'Length);
   begin
      Result := [others => ' '];
      Length := Kept;
      if Kept > 0 then
         Result (Result'First .. Result'First + Kept - 1) :=
           Text (Text'First .. Text'First + Kept - 1);
      end if;
      Matched := True;
   end Emit;

   procedure Expand_Leading
     (Cmd      : String;
      Rest     : String;
      Has_Here : Boolean;
      Result   : out String;
      Length   : out Natural;
      Matched  : out Boolean)
   is
      Verb : constant String := Strip_Colon (Cmd);
      R    : constant String := Trim (Rest);
   begin
      Result := [others => ' '];
      Length := 0;
      Matched := False;

      if Verb = "ls" or else Cmd = "fs.list" then
         if R'Length = 0 then
            Emit ("(fs.list " & Base_Place (Has_Here) & ")", Result, Length, Matched);
         elsif R (R'First) = '(' then
            Emit ("(fs.list " & R & ")", Result, Length, Matched);
         else
            Emit ("(fs.list " & Place_Expr (R, Has_Here) & ")", Result, Length, Matched);
         end if;
      elsif Verb = "cd" then
         if R'Length = 0 then
            Emit ("(define here (fs.home))", Result, Length, Matched);
         elsif R = ".." then
            Emit ("(define here (fs.up " & Base_Place (Has_Here) & "))", Result, Length, Matched);
         else
            Emit ("(define here " & Place_Expr (R, Has_Here) & ")", Result, Length, Matched);
         end if;
      elsif Verb = "pwd" and then R'Length = 0 then
         Emit (Base_Place (Has_Here), Result, Length, Matched);
      elsif Verb = "places" and then R'Length = 0 then
         Emit ("(fs.places)", Result, Length, Matched);
      elsif (Verb = "cat" or else Cmd = "fs.read") and then R'Length > 0 then
         if R (R'First) = '(' then
            Emit ("(fs.read " & R & ")", Result, Length, Matched);
         else
            Emit ("(fs.read (Excerpt child => " & Child_Expr (R, Has_Here) &
                  " offset => 0 length => 8192))", Result, Length, Matched);
         end if;
      elsif Verb = "ps" and then R'Length = 0 then
         Emit ("(proc.list)", Result, Length, Matched);
      elsif Verb = "zones" and then R'Length = 0 then
         Emit ("(authority.zones)", Result, Length, Matched);
      elsif Verb = "zone" and then R'Length > 0 then
         Emit ("(authority.zone " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "zone-create" and then R'Length > 0 then
         Emit ("(authority.create " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "zone-pause" and then R'Length > 0 then
         Emit ("(authority.pause " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "zone-resume" and then R'Length > 0 then
         Emit ("(authority.resume " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "zone-wipe" and then R'Length > 0 then
         Emit ("(authority.wipe " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "zone-export" then
         Emit ("(authority.export " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "authority" then
         if R'Length = 0 then
            Emit ("(authority.self)", Result, Length, Matched);
         else
            Emit ("(authority.of " & R & ")", Result, Length, Matched);
         end if;
      elsif Verb = "trust" then
         if R'Length = 0 then
            Emit ("(trust.kernel)", Result, Length, Matched);
         else
            Emit ("(trust.of " & Quote (R) & ")", Result, Length, Matched);
         end if;
      elsif Verb = "signers" and then R'Length = 0 then
         Emit ("(trust.signers)", Result, Length, Matched);
      elsif Verb = "signer" and then R'Length > 0 then
         Emit ("(trust.signer " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "logs" then
         if R'Length = 0 then
            Emit ("(logs.recent ""desktop"")", Result, Length, Matched);
         else
            Emit ("(logs.recent " & Quote (R) & ")", Result, Length, Matched);
         end if;
      elsif Verb = "metrics" then
         if R'Length = 0 then
            Emit ("(metrics.series (Metric_Selector name => """" source => """"))",
                  Result, Length, Matched);
         else
            Emit ("(metrics.series (Metric_Selector name => " & Quote (R) &
                  " source => """"))", Result, Length, Matched);
         end if;
      elsif Verb = "dns" and then R'Length > 0 then
         Emit ("(net.dns.lookup " & Quote (R) & ")", Result, Length, Matched);
      elsif Verb = "wifi" and then R'Length = 0 then
         Emit ("(wifi.scan)", Result, Length, Matched);
      elsif Verb = "power" and then R'Length = 0 then
         Emit ("(power.sources)", Result, Length, Matched);
      elsif Verb = "gpu" and then R'Length = 0 then
         Emit ("(graphics.report)", Result, Length, Matched);
      elsif Verb = "time" and then R'Length = 0 then
         Emit ("(clock.monotonic-ms)", Result, Length, Matched);
      elsif (Verb = "build" or else Verb = "ccl-build") and then R'Length > 0 then
         Emit ("(programs.build (Input_File name => " & Quote (R) & "))",
               Result, Length, Matched);
      elsif Verb = "run" and then R'Length > 0 then
         Emit ("(programs.run (Input_File name => " & Quote (R) & "))",
               Result, Length, Matched);
      elsif (Verb = "generations" or else Verb = "snapshots") and then R'Length = 0 then
         Emit ("(snapshots.list)", Result, Length, Matched);
      elsif Verb = "snapshot-status" and then R'Length = 0 then
         Emit ("(snapshots.status)", Result, Length, Matched);
      elsif Verb = "snapshot-show" and then R'Length > 0 then
         Emit ("(snapshots.show " & R & ")", Result, Length, Matched);
      elsif Verb = "snapshot-diff" and then R'Length > 0 then
         Emit ("(snapshots.diff " & R & ")", Result, Length, Matched);
      elsif Verb = "storehouse" and then R'Length = 0 then
         Emit ("(fs.list (Place root => ""@system"" path => ""work/remote/out""))",
               Result, Length, Matched);
      elsif Verb = "confirm" and then R'Length = 0 then
         Emit ("(snapshots.confirm)", Result, Length, Matched);
      elsif Verb = "rollback" then
         Emit ("(snapshots.rollback " & (if R'Length > 0 then R else "60") & ")",
               Result, Length, Matched);
      elsif Verb = "activate" and then R'Length > 0 then
         declare
            Sp : Natural := 0;
         begin
            for I in R'Range loop
               if R (I) = ' ' then
                  Sp := I;
                  exit;
               end if;
            end loop;
            if Sp > R'First and then Sp < R'Last then
               declare
                  Svc : constant String := Trim (R (R'First .. Sp - 1));
                  Dig : constant String := Trim (R (Sp + 1 .. R'Last));
               begin
                  if Svc'Length > 0 and then Dig'Length > 0 then
                     Emit ("(snapshots.activate (Activate_Request service => " & Quote (Svc) &
                           " digest => " & Quote (Dig) &
                           " try_seconds => 60 label => ""console activate""))",
                           Result, Length, Matched);
                  end if;
               end;
            end if;
         end;
      elsif Verb = "wc" and then R'Length > 0 then
         Emit ("(wait (wc.outcome (wc.run (Wc_Parameters path => " & Quote (R) & " content => """"))))",
               Result, Length, Matched);
      elsif Verb = "wc-text" and then R'Length > 0 then
         Emit ("(wait (wc.outcome (wc.run (Wc_Parameters path => """" content => " & Quote (R) & "))))",
               Result, Length, Matched);
      elsif Verb = "sysinfo" and then R'Length = 0 then
         Emit ("(wait (sysinfo.outcome (sysinfo.run (Sysinfo_Parameters verbose => false))))",
               Result, Length, Matched);
      elsif (Verb = "spawn" or else Verb = "start") and then R'Length > 0 then
         declare
            Split : Natural := 0;
         begin
            for I in R'Range loop
               if Is_Space (R (I)) then
                  Split := I;
                  exit;
               end if;
            end loop;
            if Split > R'First and then Split < R'Last then
               declare
                  Alias : constant String := Trim (Strip_Quotes (R (R'First .. Split - 1)));
                  Prog  : constant String := Trim (Strip_Quotes (R (Split + 1 .. R'Last)));
               begin
                  if Alias'Length > 0 and then Prog'Length > 0 then
                     Emit ("(proc.spawn (Spawn_Process name => " & Quote (Alias) &
                           " program => " & Quote (Prog) & "))",
                           Result, Length, Matched);
                  end if;
               end;
            else
               declare
                  Prog      : constant String := Trim (Strip_Quotes (R));
                  Base_From : Integer := Prog'First;
                  Base_To   : Integer := Prog'Last;
               begin
                  if Prog'Length > 0 then
                     for I in Prog'Range loop
                        if Prog (I) = '/' and then I < Prog'Last then
                           Base_From := I + 1;
                        end if;
                     end loop;
                     if Base_To - Base_From + 1 > 4
                       and then (Prog (Base_To - 3 .. Base_To) = ".app"
                                 or else Prog (Base_To - 3 .. Base_To) = ".svc")
                     then
                        Base_To := Base_To - 4;
                     end if;
                     declare
                        Derived : constant String := Prog (Base_From .. Base_To);
                     begin
                        Emit ("(proc.spawn (Spawn_Process name => " & Quote (Derived) &
                              " program => " & Quote (Prog) & "))",
                              Result, Length, Matched);
                     end;
                  end if;
               end;
            end if;
         end;
      elsif Verb = "stop" and then R'Length > 0 then
         Emit ("(proc.stop " & Quote (Trim (Strip_Quotes (R))) & ")",
               Result, Length, Matched);
      elsif (Verb = "disconnect" or else Verb = "unsplice") and then R'Length > 0 then
         Emit ("(proc.disconnect " & Quote (Trim (Strip_Quotes (R))) & ")",
               Result, Length, Matched);
      end if;
   end Expand_Leading;

   procedure Expand_Pipe_Stage
     (Prev    : String;
      Cmd     : String;
      Rest    : String;
      Result  : out String;
      Length  : out Natural;
      Matched : out Boolean)
   is
      R : constant String := Trim (Rest);
   begin
      Result := [others => ' '];
      Length := 0;
      Matched := False;

      if Cmd = "lines" and then R'Length = 0 then
         Emit ("(lines " & Prev & ")", Result, Length, Matched);
      elsif Cmd = "head" then
         Emit ("(first " & (if R'Length > 0 then R else "10") & " " & Prev & ")",
               Result, Length, Matched);
      elsif Cmd = "tail" then
         Emit ("(last " & (if R'Length > 0 then R else "10") & " " & Prev & ")",
               Result, Length, Matched);
      elsif Cmd = "grep" and then R'Length > 0 then
         Emit ("(where (fn ((line String)) (contains " & Quote (R) & " line)) " & Prev & ")",
               Result, Length, Matched);
      elsif Cmd = "count" and then R'Length = 0 then
         Emit ("(length " & Prev & ")", Result, Length, Matched);
      elsif Cmd = "run" and then R'Length = 0 then
         --  programs.build returns Task<Build_Artifact> immediately (background
         --  by default), so `build ... |> run` awaits the Task non-blockingly
         --  and runs the signed artifact the instant it completes.
         Emit ("(programs.run-artifact (wait " & Prev & "))", Result, Length, Matched);
      elsif Cmd = "promote" and then R'Length > 0 then
         --  `build <component.ccl> |> promote <service.svc>` awaits the signed
         --  Build_Artifact and activates its Storehouse digest with 60s Try-It.
         Emit ("(snapshots.activate (Activate_Request service => " & Quote (R) &
               " digest => (field (wait " & Prev & ") digest)" &
               " try_seconds => 60 label => ""console promote""))",
               Result, Length, Matched);
      end if;
   end Expand_Pipe_Stage;

   function Summary return String is
     ("Console Prelude aliases (PowerShell/Nushell style -> typed CCL):" & ASCII.LF &
      "  ls [path]        -> (fs.list Place)         cd [path|..] -> (define here Place)" & ASCII.LF &
      "  pwd / places     -> here / accessible dirs  cat <path>   -> (fs.read Excerpt)" & ASCII.LF &
      "  ps               -> (proc.list)             logs [svc]   -> (logs.recent svc)" & ASCII.LF &
      "  zones / zone <n> -> live Trust Zones & 5-W  authority [pid] -> 5-W effective authority" & ASCII.LF &
      "  trust [target]   -> (trust.kernel/.of)      signers / signer <id> -> trusted signers" & ASCII.LF &
      "  zone-create/pause/resume/wipe/export <name> -> declarative Trust Zone admin CLI" & ASCII.LF &
      "  build <comp>     -> (programs.build ...)    run <path>   -> (programs.run ...)" & ASCII.LF &
      "  generations      -> (snapshots.list)        snapshot-show N -> (snapshots.show N)" & ASCII.LF &
      "  storehouse       -> staged artifacts        confirm / rollback [s] -> snapshots" & ASCII.LF &
      "  wc <path>        -> (wc.run ...)            sysinfo      -> (sysinfo.run ...)" & ASCII.LF &
      "  spawn [name] <p> -> (proc.spawn ...)        stop / disconnect <name> -> proc.*" & ASCII.LF &
      "  |> lines / words / distinct / grep / head [n] / tail [n] / count / run / promote <service.svc>");

end CCL.Console_Prelude;
