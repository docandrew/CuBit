------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native thin IPC client for :snapshots / :snapshot commands in CCL Console.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL_Native_Bindings;
with CuBit.Snapshot_Client;
with CuBit.Snapshot_Protocol;

package body CCL_Snapshot_Commands is

   package SC renames CuBit.Snapshot_Client;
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

   procedure Put (Text : String; Output : out String; Length : out Natural) is
   begin
      Output := [others => ' '];
      Length := Natural'Min (Text'Length, Output'Length);
      if Length > 0 then
         Output (Output'First .. Output'First + Length - 1) :=
           Text (Text'First .. Text'First + Length - 1);
      end if;
   end Put;

   function Trim (S : String) return String is
      F : Natural := S'First;
      L : Natural := S'Last;
   begin
      while F <= L and then S (F) = ' ' loop F := F + 1; end loop;
      while L >= F and then S (L) = ' ' loop L := L - 1; end loop;
      return (if F > L then "" else S (F .. L));
   end Trim;

   procedure Split_Word (S : String; Word_Last : out Natural; Rest_First : out Natural) is
      I : Natural := S'First;
   begin
      while I <= S'Last and then S (I) /= ' ' loop
         I := I + 1;
      end loop;
      Word_Last := I - 1;
      while I <= S'Last and then S (I) = ' ' loop
         I := I + 1;
      end loop;
      Rest_First := I;
   end Split_Word;

   procedure Parse_U64 (S : String; Val : out Unsigned_64; Valid : out Boolean) is
      Acc : Unsigned_64 := 0;
   begin
      Val := 0;
      Valid := False;
      if S'Length = 0 or else S'Length > 10 then
         return;
      end if;
      for C of S loop
         if C not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      Val := Acc;
      Valid := True;
   end Parse_U64;

   function Decimal (V : Unsigned_64) return String is
      Img : constant String := V'Image;
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Decimal;

   type Reply_Buf_Access is access String (1 .. CuBit.Snapshot_Protocol.Buffer_Bytes);
   Buf : constant Reply_Buf_Access := new String (1 .. CuBit.Snapshot_Protocol.Buffer_Bytes);

   procedure Execute
     (Arguments : String;
      Output    : out String;
      Length    : out Natural)
   is
      Args : constant String := Trim (Arguments);
      WL, RF : Natural;
      OK : Boolean;
      Len : Natural := 0;
      Cur, Lat, Rem_S, Out_Code, Detail, New_N, Removed, Kept, Exit_C : Unsigned_64;
      Try_Act, Starred : Boolean;
   begin
      Ensure_Bound;
      if not SC.Has_Observer then
         Put ("snapshots.svc is not available in this session", Output, Length);
         return;
      end if;

      if Args'Length = 0 then
         SC.List (Buf.all, Len, Cur, OK);
         if OK and then Len > 0 then
            Put (Buf (1 .. Len), Output, Length);
         elsif OK then
            Put ("no snapshots yet (current #0 factory image)", Output, Length);
         else
            Put ("snapshots.svc list failed", Output, Length);
         end if;
         return;
      end if;

      Split_Word (Args, WL, RF);
      declare
         Cmd  : constant String := Args (Args'First .. WL);
         Rest : constant String := (if RF <= Args'Last then Args (RF .. Args'Last) else "");
      begin
         if Cmd = "list" then
            SC.List (Buf.all, Len, Cur, OK);
            Put ((if OK and then Len > 0 then Buf (1 .. Len)
                  elsif OK then "no snapshots yet (current #0)"
                  else "snapshots.svc list failed"), Output, Length);
         elsif Cmd = "status" then
            SC.Status (Cur, Lat, Try_Act, Rem_S, OK);
            if OK then
               Put ("current #" & Decimal (Cur) & ", latest #" & Decimal (Lat) &
                    (if Try_Act then " [TRY-IT: " & Decimal (Rem_S) & "s left — run :snapshot confirm]"
                     else ""), Output, Length);
            else
               Put ("snapshots.svc status failed", Output, Length);
            end if;
         elsif Cmd = "show" then
            declare
               N : Unsigned_64; V : Boolean;
            begin
               Parse_U64 (Rest, N, V);
               if not V then
                  Put ("usage: :snapshot show N", Output, Length);
                  return;
               end if;
               SC.Show (N, Buf.all, Len, OK);
               Put ((if OK then Buf (1 .. Len) else "snapshot #" & Decimal (N) & " not found"), Output, Length);
            end;
         elsif Cmd = "diff" then
            declare
               W2, R2 : Natural;
               A, B : Unsigned_64; VA, VB : Boolean;
            begin
               Split_Word (Rest, W2, R2);
               Parse_U64 (Rest (Rest'First .. W2), A, VA);
               Parse_U64 ((if R2 <= Rest'Last then Rest (R2 .. Rest'Last) else ""), B, VB);
               if not VA or else not VB then
                  Put ("usage: :snapshot diff A B", Output, Length);
                  return;
               end if;
               SC.Diff (A, B, Buf.all, Len, OK);
               Put ((if OK then Buf (1 .. Len) else "snapshot diff failed"), Output, Length);
            end;
         elsif Cmd = "export" then
            declare
               N : Unsigned_64; V : Boolean;
            begin
               Parse_U64 (Rest, N, V);
               if not V then
                  Put ("usage: :snapshot export N", Output, Length);
                  return;
               end if;
               SC.Export_Declarative (N, Buf.all, Len, OK);
               Put ((if OK then Buf (1 .. Len) else "snapshot export failed"), Output, Length);
            end;
         elsif Cmd = "record" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            SC.Record_Snapshot (Rest, New_N, OK);
            Put ((if OK then "recorded starred snapshot #" & Decimal (New_N)
                  else "record snapshot failed"), Output, Length);
         elsif Cmd = "switch" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               W2, R2 : Natural;
               N, Try_S : Unsigned_64 := 0; VN, VT : Boolean := True;
            begin
               Split_Word (Rest, W2, R2);
               Parse_U64 (Rest (Rest'First .. W2), N, VN);
               if R2 <= Rest'Last then
                  Parse_U64 (Rest (R2 .. Rest'Last), Try_S, VT);
               end if;
               if not VN or else not VT then
                  Put ("usage: :snapshot switch N [try_seconds]", Output, Length);
                  return;
               end if;
               SC.Switch_To (N, Try_S, Out_Code, Detail, Cur, Buf.all, Len, OK);
               Put ((if OK and then Len > 0 then Buf (1 .. Len)
                     elsif OK then "switched to #" & Decimal (Cur)
                     else "snapshot switch refused"), Output, Length);
            end;
         elsif Cmd = "rollback" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               Try_S : Unsigned_64 := 0; VT : Boolean := True;
            begin
               if Rest'Length > 0 then
                  Parse_U64 (Rest, Try_S, VT);
               end if;
               if not VT then
                  Put ("usage: :snapshot rollback [try_seconds]", Output, Length);
                  return;
               end if;
               SC.Rollback (Try_S, Out_Code, Detail, Cur, Buf.all, Len, OK);
               Put ((if OK and then Len > 0 then Buf (1 .. Len)
                     elsif OK then "rolled back to #" & Decimal (Cur)
                     else "snapshot rollback refused"), Output, Length);
            end;
         elsif Cmd = "revert" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               W2, R2 : Natural;
               N : Unsigned_64; VN : Boolean;
            begin
               Split_Word (Rest, W2, R2);
               Parse_U64 ((if R2 <= Rest'Last then Rest (R2 .. Rest'Last) else ""), N, VN);
               if Rest'Length = 0 or else not VN then
                  Put ("usage: :snapshot revert <service.svc> N", Output, Length);
                  return;
               end if;
               SC.Revert_Service (Rest (Rest'First .. W2), N, 0, Out_Code, Detail, Cur, Buf.all, Len, OK);
               Put ((if OK and then Len > 0 then Buf (1 .. Len)
                     elsif OK then "reverted service to #" & Decimal (N)
                     else "service revert refused"), Output, Length);
            end;
         elsif Cmd = "star" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               N : Unsigned_64; VN : Boolean;
            begin
               Parse_U64 (Rest, N, VN);
               if not VN then
                  Put ("usage: :snapshot star N", Output, Length);
                  return;
               end if;
               SC.Toggle_Star (N, Starred, OK);
               Put ((if OK then "snapshot #" & Decimal (N) &
                                (if Starred then " starred (GC-protected)" else " unstarred")
                     else "star toggle failed"), Output, Length);
            end;
         elsif Cmd = "confirm" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            SC.Confirm_Try (Cur, OK);
            Put ((if OK then "confirmed Try-It snapshot #" & Decimal (Cur) & " permanent"
                  else "no active Try-It snapshot to confirm"), Output, Length);
         elsif Cmd = "build" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            if Rest'Length = 0 then
               Put ("usage: :snapshot build <userspace/.../component.ccl>", Output, Length);
               return;
            end if;
            SC.Build_Component (Rest, Exit_C, Buf.all, Len, OK);
            Put ((if OK and then Len > 0 then Buf (1 .. Len)
                  elsif OK then "ccl-build exit=" & Decimal (Exit_C)
                  else "snapshot build failed"), Output, Length);
         elsif Cmd = "activate" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               W2, R2, W3, R3 : Natural;
               Try_S : Unsigned_64 := 0;
               VT : Boolean := True;
            begin
               Split_Word (Rest, W2, R2);
               if Rest'Length = 0 or else R2 > Rest'Last then
                  Put ("usage: :snapshot activate <service.svc> <64-hex-sha256> [try_seconds]", Output, Length);
                  return;
               end if;
               Split_Word (Rest (R2 .. Rest'Last), W3, R3);
               if R3 <= Rest'Last then
                  Parse_U64 (Rest (R3 .. Rest'Last), Try_S, VT);
               end if;
               if not VT or else (W3 - R2 + 1) /= 64 then
                  Put ("usage: :snapshot activate <service.svc> <64-hex-sha256> [try_seconds]", Output, Length);
                  return;
               end if;
               SC.Activate_Digest
                 (Service => Rest (Rest'First .. W2),
                  Hex_Digest => Rest (R2 .. W3),
                  Try_Seconds => Try_S,
                  Label => "console-activate",
                  Outcome => Out_Code, Detail => Detail, Current => Cur,
                  Message => Buf.all, Msg_Length => Len, OK => OK);
               Put ((if OK and then Len > 0 then Buf (1 .. Len)
                     elsif OK then "activated #" & Decimal (Cur)
                     else "activate refused"), Output, Length);
            end;
         elsif Cmd = "run" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            if Rest'Length /= 64 then
               Put ("usage: :snapshot run <64-hex-sha256>", Output, Length);
               return;
            end if;
            SC.Run_Digest (Rest, Exit_C, Buf.all, Len, OK);
            Put ((if OK and then Len > 0 then Buf (1 .. Len)
                  elsif OK then "ran exit=" & Decimal (Exit_C)
                  else "snapshot run failed"), Output, Length);
         elsif Cmd = "gc" then
            if not SC.Has_Control then
               Put ("refused: this session lacks snapshots-control authority", Output, Length);
               return;
            end if;
            declare
               Keep : Unsigned_64 := 5; VK : Boolean := True;
            begin
               if Rest'Length > 0 then
                  Parse_U64 (Rest, Keep, VK);
               end if;
               if not VK then
                  Put ("usage: :snapshot gc [keep_recent]", Output, Length);
                  return;
               end if;
               SC.GC_Storehouse (Keep, Removed, Kept, OK);
               Put ((if OK then "storehouse GC: removed " & Decimal (Removed) &
                                " snapshot(s), kept " & Decimal (Kept)
                     else "storehouse GC failed"), Output, Length);
            end;
         else
            Put ("usage: :snapshots | :snapshot status|list|show N|diff A B|export N|" &
                 "record LABEL|switch N [TRY_S]|rollback [TRY_S]|revert SVC N|star N|" &
                 "confirm|build REL_PATH|activate SVC SHA256 [TRY_S]|run SHA256|gc [KEEP]", Output, Length);
         end if;
      end;
   end Execute;

end CCL_Snapshot_Commands;
