pragma Ada_2022;
with CuBit.Handles;
with CuBit.Snapshot_Client;
with CuBit.Snapshot_Protocol;
with CCL_Native_Bindings;

package body CCL_Snapshots is
   package SC renames CuBit.Snapshot_Client;
   package Snaps renames CCL.Interfaces.Snapshots;

   Bound : Boolean := False;

   procedure Ensure_Bound is
   begin
      if not Bound then
         SC.Bind
           (Observer => CCL_Native_Bindings.Snapshots_Observer,
            Control  => CCL_Native_Bindings.Snapshots_Control);
         Bound := True;
      end if;
   end Ensure_Bound;

   function Available return Boolean is
     (CuBit.Handles.Valid (CCL_Native_Bindings.Snapshots_Observer));

   procedure Put (Src : String; Dst : out String; Len : out Natural) is
   begin
      Dst := [others => ' '];
      Len := Natural'Min (Src'Length, Dst'Length);
      if Len > 0 then
         Dst (Dst'First .. Dst'First + Len - 1) := Src (Src'First .. Src'First + Len - 1);
      end if;
   end Put;

   function Decimal (V : Unsigned_64) return String is
      Img : constant String := V'Image;
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Decimal;

   type Reply_Buf_Access is access String (1 .. CuBit.Snapshot_Protocol.Buffer_Bytes);
   Buf : constant Reply_Buf_Access := new String (1 .. CuBit.Snapshot_Protocol.Buffer_Bytes);

   --  Parse Summary_Line:
   --  #N [*] [[ACTIVE]] ["label"] (origin, P pins, S settings...)
   procedure Parse_Line (Line : String; Item : out Snaps.Snapshot_Entry; Valid : out Boolean) is
      Pos : Natural := Line'First;
      N   : Unsigned_64 := 0;
   begin
      Item := (others => <>);
      Valid := False;
      if Line'Length < 2 or else Line (Pos) /= '#' then
         return;
      end if;
      Pos := Pos + 1;
      if Pos > Line'Last or else Line (Pos) not in '0' .. '9' then
         return;
      end if;
      while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
         N := N * 10 + Unsigned_64 (Character'Pos (Line (Pos)) - Character'Pos ('0'));
         Pos := Pos + 1;
      end loop;
      Item.Number := Integer_64 (N);
      Valid := True;

      while Pos <= Line'Last loop
         while Pos <= Line'Last and then Line (Pos) = ' ' loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Line'Last;

         if Line (Pos) = '*' then
            Item.Starred := True;
            Pos := Pos + 1;
         elsif Pos + 7 <= Line'Last and then Line (Pos .. Pos + 7) = "[ACTIVE]" then
            Item.Current := True;
            Pos := Pos + 8;
         elsif Line (Pos) = '"' then
            declare
               Q_Start : constant Natural := Pos + 1;
               Q_End   : Natural := Q_Start;
            begin
               while Q_End <= Line'Last and then Line (Q_End) /= '"' loop
                  Q_End := Q_End + 1;
               end loop;
               if Q_End > Q_Start then
                  Put (Line (Q_Start .. Q_End - 1), Item.Label, Item.Label_Len);
               end if;
               Pos := (if Q_End <= Line'Last then Q_End + 1 else Line'Last + 1);
            end;
         elsif Line (Pos) = '(' then
            declare
               S_End : constant Natural := Line'Last;
            begin
               if S_End > Pos and then Line (S_End) = ')' then
                  Put (Line (Pos + 1 .. S_End - 1), Item.Summary, Item.Summary_Len);
               else
                  Put (Line (Pos .. Line'Last), Item.Summary, Item.Summary_Len);
               end if;
            end;
            exit;
         else
            Put (Line (Pos .. Line'Last), Item.Summary, Item.Summary_Len);
            exit;
         end if;
      end loop;
   end Parse_Line;

   procedure Status
     (Current         : out Integer_64;
      Latest          : out Integer_64;
      Try_Active      : out Boolean;
      Try_Remaining_S : out Integer_64;
      Success         : out Boolean;
      Why             : out CuBit.Failures.Failure)
   is
      Cur, Lat, Rem_S : Unsigned_64;
      OK : Boolean;
   begin
      Current := 0; Latest := 0; Try_Active := False; Try_Remaining_S := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Observer then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-observer not granted");
         return;
      end if;
      SC.Status (Cur, Lat, Try_Active, Rem_S, OK);
      if not OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "snapshots.svc status failed");
         return;
      end if;
      Current := Integer_64 (Cur);
      Latest := Integer_64 (Lat);
      Try_Remaining_S := Integer_64 (Rem_S);
      Success := True;
   end Status;

   procedure List
     (Entries : out Snaps.Snapshot_Entry_Array;
      Count   : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Len : Natural := 0;
      Cur : Unsigned_64;
      OK  : Boolean;
      Pos : Natural := 1;
   begin
      Entries := [others => (others => <>)];
      Count := 0; Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Observer then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-observer not granted");
         return;
      end if;
      SC.List (Buf.all, Len, Cur, OK);
      if not OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "snapshots.svc list failed");
         return;
      end if;
      while Pos <= Len and then Count < Entries'Length loop
         declare
            Stop : Natural := Pos;
            Item : Snaps.Snapshot_Entry;
            V    : Boolean;
         begin
            while Stop <= Len and then Buf (Stop) /= ASCII.LF loop
               Stop := Stop + 1;
            end loop;
            if Stop > Pos then
               Parse_Line (Buf (Pos .. Stop - 1), Item, V);
               if V then
                  Count := Count + 1;
                  Entries (Entries'First + Count - 1) := Item;
               end if;
            end if;
            Pos := Stop + 1;
         end;
      end loop;
      Success := True;
   end List;

   procedure Show
     (Number  : Integer_64;
      Text    : out String;
      Length  : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Len : Natural := 0;
      OK  : Boolean;
   begin
      Text := [others => ' ']; Length := 0; Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Observer then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-observer not granted");
         return;
      end if;
      if Number < 0 then
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "snapshot number must be >= 0");
         return;
      end if;
      SC.Show (Unsigned_64 (Number), Buf.all, Len, OK);
      if not OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Found, "snapshot not found");
         return;
      end if;
      Put (Buf (1 .. Len), Text, Length);
      Success := True;
   end Show;

   procedure Diff
     (Target  : Integer_64;
      Text    : out String;
      Length  : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Cur, Lat, Rem_S : Unsigned_64;
      Try_A, OK : Boolean;
      Len : Natural := 0;
   begin
      Text := [others => ' ']; Length := 0; Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Observer then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-observer not granted");
         return;
      end if;
      if Target < 0 then
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "snapshot number must be >= 0");
         return;
      end if;
      SC.Status (Cur, Lat, Try_A, Rem_S, OK);
      if not OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "snapshots.svc status failed");
         return;
      end if;
      SC.Diff (Unsigned_64 (Target), Cur, Buf.all, Len, OK);
      if not OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Found, "snapshot diff failed");
         return;
      end if;
      Put (Buf (1 .. Len), Text, Length);
      Success := True;
   end Diff;

   procedure Record_Snap
     (Label   : String;
      OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      New_N : Unsigned_64 := 0;
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      SC.Record_Snapshot (Label, New_N, OK);
      Current := Integer_64 (New_N);
      if OK then
         Put ("recorded starred snapshot #" & Decimal (New_N), Message, Msg_Len);
      else
         Put ("record snapshot failed", Message, Msg_Len);
      end if;
      Success := True;
   end Record_Snap;

   procedure Activate
     (Service     : String;
      Digest      : String;
      Try_Seconds : Integer_64;
      Label       : String;
      OK          : out Boolean;
      Current     : out Integer_64;
      Message     : out String;
      Msg_Len     : out Natural;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure)
   is
      Out_Code, Detail, Cur : Unsigned_64 := 0;
      Len : Natural := 0;
      Try_U : constant Unsigned_64 := (if Try_Seconds > 0 then Unsigned_64 (Try_Seconds) else 0);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      if Digest'Length /= 64 then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Invalid_Argument, "activate requires a 64-character hex SHA-256 digest");
         return;
      end if;
      SC.Activate_Digest
        (Service => Service, Hex_Digest => Digest, Try_Seconds => Try_U,
         Label => (if Label'Length > 0 then Label else "ccl-activate"),
         Outcome => Out_Code, Detail => Detail, Current => Cur,
         Message => Buf.all, Msg_Length => Len, OK => OK);
      Current := Integer_64 (Cur);
      if Len > 0 then
         Put (Buf (1 .. Len), Message, Msg_Len);
      elsif OK then
         Put ("activated #" & Decimal (Cur), Message, Msg_Len);
      else
         Put ("activate refused", Message, Msg_Len);
      end if;
      Success := True;
   end Activate;

   procedure Switch
     (Target  : Integer_64;
      OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Out_Code, Detail, Cur : Unsigned_64 := 0;
      Len : Natural := 0;
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      if Target < 0 then
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "snapshot number must be >= 0");
         return;
      end if;
      SC.Switch_To
        (Target => Unsigned_64 (Target), Try_Seconds => 60,
         Outcome => Out_Code, Detail => Detail, Current => Cur,
         Message => Buf.all, Msg_Length => Len, OK => OK);
      Current := Integer_64 (Cur);
      if Len > 0 then
         Put (Buf (1 .. Len), Message, Msg_Len);
      elsif OK then
         Put ("switched to #" & Decimal (Cur) & " (Try-It 60s)", Message, Msg_Len);
      else
         Put ("switch refused", Message, Msg_Len);
      end if;
      Success := True;
   end Switch;

   procedure Confirm
     (OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Cur : Unsigned_64 := 0;
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      SC.Confirm_Try (Cur, OK);
      Current := Integer_64 (Cur);
      if OK then
         Put ("confirmed snapshot #" & Decimal (Cur) & " permanent", Message, Msg_Len);
      else
         Put ("no active Try-It snapshot to confirm", Message, Msg_Len);
      end if;
      Success := True;
   end Confirm;

   procedure Rollback
     (Try_Seconds : Integer_64;
      OK          : out Boolean;
      Current     : out Integer_64;
      Message     : out String;
      Msg_Len     : out Natural;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure)
   is
      Out_Code, Detail, Cur : Unsigned_64 := 0;
      Len : Natural := 0;
      Try_U : constant Unsigned_64 := (if Try_Seconds > 0 then Unsigned_64 (Try_Seconds) else 0);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      SC.Rollback
        (Try_Seconds => Try_U, Outcome => Out_Code, Detail => Detail, Current => Cur,
         Message => Buf.all, Msg_Length => Len, OK => OK);
      Current := Integer_64 (Cur);
      if Len > 0 then
         Put (Buf (1 .. Len), Message, Msg_Len);
      elsif OK then
         Put ("rolled back to #" & Decimal (Cur), Message, Msg_Len);
      else
         Put ("rollback refused", Message, Msg_Len);
      end if;
      Success := True;
   end Rollback;

   procedure GC
     (Keep_Recent : Integer_64;
      OK          : out Boolean;
      Removed     : out Integer_64;
      Kept        : out Integer_64;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure)
   is
      Rem_U, Kept_U : Unsigned_64 := 0;
      Keep_U : constant Unsigned_64 := (if Keep_Recent > 0 then Unsigned_64 (Keep_Recent) else 5);
   begin
      OK := False; Removed := 0; Kept := 0; Success := False; Why := (others => <>);
      Ensure_Bound;
      if not SC.Has_Control then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "snapshots-control not granted");
         return;
      end if;
      SC.GC_Storehouse (Keep_U, Rem_U, Kept_U, OK);
      Removed := Integer_64 (Rem_U);
      Kept := Integer_64 (Kept_U);
      Success := True;
   end GC;

end CCL_Snapshots;
