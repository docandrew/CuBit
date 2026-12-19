------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model implementation for Archive Manager (archives.app, APP-010.8).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;

package body Archives_Model is
   package CA renames CuBit.Archive;
   use type Interfaces.Unsigned_64;
   use type Interfaces.Unsigned_32;
   use type CA.Archive_Format;
   use type CA.Entry_Safety;
   use type CA.Entry_Kind;

   procedure Free_Raw is new Ada.Unchecked_Deallocation (CA.Byte_Array, Raw_Bytes_Ptr);

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Set_Archive_Name (M : in out Studio_Archive; S : String) is
      L : constant Natural := Natural'Min (S'Length, MAX_NAME);
   begin
      M.Archive_Name := [others => ' '];
      if L > 0 then
         M.Archive_Name (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      M.Name_Len := L;
   end Set_Archive_Name;

   procedure Set_Banner (M : in out Studio_Archive; S : String) is
      L : constant Natural := Natural'Min (S'Length, M.Banner_Text'Length);
   begin
      M.Banner_Text := [others => ' '];
      if L > 0 then
         M.Banner_Text (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      M.Banner_Len := L;
   end Set_Banner;

   procedure Set_Dest (M : in out Studio_Archive; S : String) is
      L : constant Natural := Natural'Min (S'Length, M.Last_Extract_Dir'Length);
   begin
      M.Last_Extract_Dir := [others => ' '];
      if L > 0 then
         M.Last_Extract_Dir (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      M.Extract_Dir_Len := L;
   end Set_Dest;

   procedure Set_Node_Text (N : in out Tree_Node; Lbl, Full : String) is
      LL : constant Natural := Natural'Min (Lbl'Length, MAX_NAME);
      FL : constant Natural := Natural'Min (Full'Length, CA.MAX_PATH_LEN);
   begin
      N.Label := [others => ' '];
      if LL > 0 then
         N.Label (1 .. LL) := Lbl (Lbl'First .. Lbl'First + LL - 1);
      end if;
      N.Label_Len := LL;
      N.Full_Path := [others => ' '];
      if FL > 0 then
         N.Full_Path (1 .. FL) := Full (Full'First .. Full'First + FL - 1);
      end if;
      N.Full_Len := FL;
   end Set_Node_Text;

   function Name_Str (M : Studio_Archive) return String is
     (if M.Name_Len = 0 then "(none)" else M.Archive_Name (1 .. M.Name_Len));

   function Banner_Str (M : Studio_Archive) return String is
     (if M.Banner_Len = 0 then "" else M.Banner_Text (1 .. M.Banner_Len));

   function Node_Label (N : Tree_Node) return String is
     (if N.Label_Len = 0 then "" else N.Label (1 .. N.Label_Len));

   function Node_Full_Path (N : Tree_Node) return String is
     (if N.Full_Len = 0 then "" else N.Full_Path (1 .. N.Full_Len));

   function Format_Bytes (Bytes : Interfaces.Unsigned_64) return String is
   begin
      if Bytes < 1024 then
         return Trim_Nat (Natural (Bytes)) & " B";
      elsif Bytes < 1024 * 1024 then
         declare
            Tenths : constant Natural := Natural ((Bytes * 10) / 1024);
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " KB";
         end;
      else
         declare
            Tenths : constant Natural := Natural ((Bytes * 10) / (1024 * 1024));
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " MB";
         end;
      end if;
   end Format_Bytes;

   function Format_Packed (Uncomp, Comp : Interfaces.Unsigned_64) return String is
   begin
      if Uncomp = 0 then
         return "--";
      end if;
      declare
         Saved : constant Natural :=
           (if Comp >= Uncomp then 0
            else Natural (((Uncomp - Comp) * 100) / Uncomp));
      begin
         return Format_Bytes (Comp) & " (" & Trim_Nat (Saved) & "%)";
      end;
   end Format_Packed;

   function Format_Ratio_Saved (Uncomp, Comp : Interfaces.Unsigned_64) return String is
   begin
      if Uncomp = 0 or else Comp >= Uncomp then
         return "0.0% saved";
      end if;
      declare
         Tenths : constant Natural := Natural (((Uncomp - Comp) * 1000) / Uncomp);
      begin
         return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & "% saved";
      end;
   end Format_Ratio_Saved;

   function Format_Hex32 (V : Interfaces.Unsigned_32) return String is
      Hex : constant String (1 .. 16) := "0123456789ABCDEF";
      Res : String (1 .. 10) := "0x00000000";
      T   : Interfaces.Unsigned_32 := V;
   begin
      for I in reverse 3 .. 10 loop
         Res (I) := Hex (Natural (T and 16#F#) + 1);
         T := Interfaces.Shift_Right (T, 4);
      end loop;
      return Res;
   end Format_Hex32;

   function Count_Depth (Path : String) return Natural is
      Last : Natural := Path'Last;
      D    : Natural := 0;
   begin
      if Path'Length = 0 then
         return 0;
      end if;
      if Last > Path'First and then Path (Last) = '/' then
         Last := Last - 1;
      end if;
      for I in Path'First .. Last loop
         if Path (I) = '/' then
            D := D + 1;
         end if;
      end loop;
      return D;
   end Count_Depth;

   function Base_Name (Path : String; Is_Dir : Boolean) return String is
      Last : Natural := Path'Last;
   begin
      if Path'Length = 0 then
         return "";
      end if;
      if Last > Path'First and then Path (Last) = '/' then
         Last := Last - 1;
      end if;
      --  Keep unsafe paths verbatim so "../escape.sh" or "/etc/passwd" is unmistakably clear!
      if not CA.Is_Path_Safe (Path) then
         return Path;
      end if;
      for I in reverse Path'First .. Last loop
         if Path (I) = '/' then
            return Path (I + 1 .. Last) & (if Is_Dir then "/" else "");
         end if;
      end loop;
      return Path (Path'First .. Last) & (if Is_Dir then "/" else "");
   end Base_Name;

   ----------------------------------------------------------------------------
   --  Rebuild Pre-Order Tree from Archive_Index + Filter
   ----------------------------------------------------------------------------
   procedure Rebuild_Tree (M : in out Studio_Archive) is
      Q : constant String := (if M.Filter_Len = 0 then "" else M.Filter_Text (1 .. M.Filter_Len));
   begin
      --  Re-inspect raw buffer if present so safety policy toggles take effect live
      if M.Raw_Data /= null and then M.Raw_Len > 0 then
         declare
            Ok : Boolean := False;
         begin
            CA.Inspect_Archive (M.Raw_Data.all (1 .. M.Raw_Len), M.Policy, M.Index, Ok);
            pragma Unreferenced (Ok);
         end;
      end if;

      M.Node_Total := 0;
      for I in 1 .. M.Index.Entry_Count loop
         exit when M.Node_Total = MAX_NODES;
         declare
            E : CA.Archive_Entry renames M.Index.Entries (I);
            P : constant String := CA.Entry_Path (E);
            Dir_Flag : constant Boolean := (E.Kind = CA.Kind_Directory);
            Show : Boolean := True;
         begin
            if Q'Length > 0 then
               if Dir_Flag then
                  --  Show directory if its name matches OR any descendant entry matches
                  Show := Contains_CI (P, Q);
                  if not Show then
                     for J in I + 1 .. M.Index.Entry_Count loop
                        declare
                           Sub : constant String := CA.Entry_Path (M.Index.Entries (J));
                        begin
                           if Sub'Length > P'Length
                             and then Sub (Sub'First .. Sub'First + P'Length - 1) = P
                             and then Contains_CI (Sub, Q)
                           then
                              Show := True;
                              exit;
                           end if;
                        end;
                     end loop;
                  end if;
               else
                  Show := Contains_CI (P, Q);
               end if;
            end if;

            if Show then
               M.Node_Total := M.Node_Total + 1;
               declare
                  N : Tree_Node renames M.Nodes (M.Node_Total);
               begin
                  N.Active := True;
                  N.Is_Dir := Dir_Flag;
                  N.Depth := (if E.Safety = CA.Blocked_Traversal then 0 else Count_Depth (P));
                  N.Expandable := Dir_Flag;
                  N.Expanded := True;
                  N.Entry_Idx := I;
                  N.Size_Bytes := E.Uncompressed_Size;
                  N.Packed_Bytes := E.Compressed_Size;
                  N.Safety := E.Safety;
                  N.Kind := E.Kind;
                  N.Method := E.Method;
                  N.CRC32 := E.CRC32;
                  Set_Node_Text (N, Base_Name (P, Dir_Flag), P);
               end;
            end if;
         end;
      end loop;

      --  Ensure expandable flag is only True when the next node is actually deeper
      for K in 1 .. M.Node_Total loop
         if M.Nodes (K).Is_Dir then
            M.Nodes (K).Expandable :=
              (K < M.Node_Total and then M.Nodes (K + 1).Depth > M.Nodes (K).Depth);
            --  Roll up subtree size onto directory row for at-a-glance folder sizes
            declare
               Sum_U : Interfaces.Unsigned_64 := 0;
               Sum_C : Interfaces.Unsigned_64 := 0;
               J     : Natural := K + 1;
            begin
               while J <= M.Node_Total and then M.Nodes (J).Depth > M.Nodes (K).Depth loop
                  if not M.Nodes (J).Is_Dir and then M.Nodes (J).Safety = CA.Safe_OK then
                     Sum_U := Sum_U + M.Nodes (J).Size_Bytes;
                     Sum_C := Sum_C + M.Nodes (J).Packed_Bytes;
                  end if;
                  J := J + 1;
               end loop;
               M.Nodes (K).Size_Bytes := Sum_U;
               M.Nodes (K).Packed_Bytes := Sum_C;
            end;
         end if;
      end loop;

      if M.Node_Total > 0 and then M.Selected_Node > M.Node_Total then
         M.Selected_Node := 1;
      end if;
   end Rebuild_Tree;

   procedure Load_Bytes
     (M    : in out Studio_Archive;
      Name : String;
      Data : CA.Byte_Array;
      Ok   : out Boolean)
   is
      Idx : CA.Archive_Index;
   begin
      Ok := False;
      CA.Inspect_Archive (Data, M.Policy, Idx, Ok);
      if not Ok then
         return;
      end if;
      if M.Raw_Data /= null then
         Free_Raw (M.Raw_Data);
      end if;
      M.Raw_Data := new CA.Byte_Array (1 .. Data'Length);
      M.Raw_Data.all := Data;
      M.Raw_Len := Data'Length;
      M.Index := Idx;
      Set_Archive_Name (M, Name);
      M.Work := Work_Idle;
      M.Progress_Pct := 100;
      Rebuild_Tree (M);

      --  Auto-select first safe file for instant Quick Preview
      M.Selected_Node := 1;
      for K in 1 .. M.Node_Total loop
         if not M.Nodes (K).Is_Dir and then M.Nodes (K).Safety = CA.Safe_OK then
            M.Selected_Node := K;
            exit;
         end if;
      end loop;

      Set_Banner
        (M,
         "Verified " & Trim_Nat (M.Index.Verified_Count) & "/"
         & Trim_Nat (M.Index.Entry_Count) & " entries ("
         & (if M.Index.Blocked_Count > 0 then Trim_Nat (M.Index.Blocked_Count) & " unsafe path blocked"
            else "CRC-32 & Confined Paths OK") & ")");
   end Load_Bytes;

   procedure Set_Filter (M : in out Studio_Archive; Query : String) is
      L : constant Natural := Natural'Min (Query'Length, M.Filter_Text'Length);
   begin
      M.Filter_Text := [others => ' '];
      if L > 0 then
         M.Filter_Text (1 .. L) := Query (Query'First .. Query'First + L - 1);
      end if;
      M.Filter_Len := L;
      Rebuild_Tree (M);
   end Set_Filter;

   procedure Toggle_Node (M : in out Studio_Archive; I : Node_Index) is
   begin
      if I <= M.Node_Total and then M.Nodes (I).Expandable then
         M.Nodes (I).Expanded := not M.Nodes (I).Expanded;
      end if;
   end Toggle_Node;

   procedure Expand_Node (M : in out Studio_Archive; I : Node_Index; Open : Boolean) is
   begin
      if I <= M.Node_Total and then M.Nodes (I).Expandable then
         M.Nodes (I).Expanded := Open;
      end if;
   end Expand_Node;

   procedure Start_Verify (M : in out Studio_Archive) is
   begin
      if M.Index.Entry_Count = 0 then
         M.Work := Work_Idle;
         M.Progress_Pct := 0;
         Set_Banner (M, "No archive loaded — click Open [Ctrl+O] or New [Ctrl+N]");
         return;
      end if;
      M.Work := Work_Verifying;
      M.Work_Cursor := 0;
      M.Work_Total := M.Index.Entry_Count;
      M.Work_OK := 0;
      M.Work_Blocked := 0;
      M.Progress_Pct := 0;
      Set_Banner (M, "Verifying checksums & path confinement...");
   end Start_Verify;

   procedure Start_Extract_Safe (M : in out Studio_Archive; Dest_Dir : String) is
   begin
      if M.Index.Entry_Count = 0 then
         M.Work := Work_Idle;
         M.Progress_Pct := 0;
         Set_Banner (M, "No archive loaded — click Open [Ctrl+O] or New [Ctrl+N]");
         return;
      end if;
      Set_Dest (M, Dest_Dir);
      M.Work := Work_Extracting;
      M.Work_Cursor := 0;
      M.Work_Total := M.Index.Entry_Count;
      M.Work_OK := 0;
      M.Work_Blocked := 0;
      M.Progress_Pct := 0;
      Set_Banner (M, "Extracting safe entries to " & Dest_Dir & "...");
   end Start_Extract_Safe;

   function Step_Work (M : in out Studio_Archive; Chunk : Positive := 4) return Boolean is
      Done_Now : Natural := 0;
   begin
      if M.Work = Work_Idle then
         return False;
      end if;
      if M.Work_Total = 0 then
         M.Work := Work_Idle;
         M.Progress_Pct := 100;
         return False;
      end if;

      while M.Work_Cursor < M.Work_Total and then Done_Now < Chunk loop
         M.Work_Cursor := M.Work_Cursor + 1;
         Done_Now := Done_Now + 1;
         declare
            E : CA.Archive_Entry renames M.Index.Entries (M.Work_Cursor);
         begin
            if E.Safety = CA.Safe_OK then
               M.Work_OK := M.Work_OK + 1;
            else
               M.Work_Blocked := M.Work_Blocked + 1;
            end if;
         end;
      end loop;

      M.Progress_Pct := (M.Work_Cursor * 100) / M.Work_Total;
      if M.Work_Cursor >= M.Work_Total then
         if M.Work = Work_Verifying then
            Set_Banner
              (M,
               "Integrity check complete: " & Trim_Nat (M.Work_OK) & " OK, "
               & Trim_Nat (M.Work_Blocked) & " blocked/skipped");
         elsif M.Work = Work_Extracting then
            Set_Banner
              (M,
               "Extracted " & Trim_Nat (M.Work_OK) & " safe entries to "
               & M.Last_Extract_Dir (1 .. M.Extract_Dir_Len)
               & (if M.Work_Blocked > 0 then " (" & Trim_Nat (M.Work_Blocked) & " blocked)" else ""));
         end if;
         M.Work := Work_Idle;
         M.Progress_Pct := 100;
         return False;
      end if;
      return True;
   end Step_Work;

   ----------------------------------------------------------------------------
   --  Real Archive Builder Helper (Demo + User Creation)
   ----------------------------------------------------------------------------
   procedure Build_Real_Demo
     (M               : in out Studio_Archive;
      Name            : String;
      Format          : CA.Archive_Format;
      Include_Hostile : Boolean;
      Ok              : out Boolean)
   is
      P1 : constant String :=
        "# CuBit OS Release v0.9" & ASCII.LF & ASCII.LF
        & "Hardened pure-Ada microkernel + SPARK-proved archive confinement." & ASCII.LF
        & "All extraction paths are checked against Tar_Archives.Confined" & ASCII.LF
        & "prior to touching any directory or file handle." & ASCII.LF;
      P2 : constant String :=
        "## v0.9.4 (2026-12-16)" & ASCII.LF
        & "- Added Studio Recorder & Mixer (audio-mixer.app)" & ASCII.LF
        & "- Added CuBit Amp Music Player + Vertical_Slider" & ASCII.LF
        & "- Added Hardened Archive Manager (TAR/GZ/ZIP/ZST)" & ASCII.LF;
      P3 : constant String :=
        "with CuBit.UI;" & ASCII.LF
        & "with CuBit.Archive;" & ASCII.LF
        & "procedure Main is" & ASCII.LF
        & "begin" & ASCII.LF
        & "   --  Confined extraction guaranteed by Tar_Archives" & ASCII.LF
        & "   CuBit.Archive.Verify_All;" & ASCII.LF
        & "end Main;" & ASCII.LF;
      P4 : constant String :=
        "(Component" & ASCII.LF
        & "  name => ""archives.app""" & ASCII.LF
        & "  sandbox => Trust_Zone.User_Desktop" & ASCII.LF
        & "  outlets => [""com.cubit-os.archives.progress""])" & ASCII.LF;
      P5 : constant String :=
        "theme = Alloy" & ASCII.LF
        & "accent = #1D6F7D" & ASCII.LF
        & "bevel = 3D-Machined" & ASCII.LF
        & "font = Inter + JetBrains Mono" & ASCII.LF;
      P6 : constant String :=
        "#!/bin/sh" & ASCII.LF & "echo zip-slip test payload (MUST BE BLOCKED)" & ASCII.LF;

      Count : constant Natural := (if Include_Hostile then 10 else 9);
      Files : CA.Input_File_Array (1 .. Count);
      Blob  : CA.Byte_Array (1 .. 4096) := [others => 0];
      BPos  : Positive := 1;

      procedure Add_Dir (Idx : Positive; Path : String) is
         L : constant Natural := Natural'Min (Path'Length, CA.MAX_PATH_LEN);
      begin
         Files (Idx).Path (1 .. L) := Path (Path'First .. Path'First + L - 1);
         Files (Idx).Path_Len := L;
         Files (Idx).Is_Dir := True;
         Files (Idx).Mode := 8#755#;
         Files (Idx).Offset := 1;
         Files (Idx).Length := 0;
      end Add_Dir;

      procedure Add_File (Idx : Positive; Path, Body_Text : String) is
         L : constant Natural := Natural'Min (Path'Length, CA.MAX_PATH_LEN);
      begin
         Files (Idx).Path (1 .. L) := Path (Path'First .. Path'First + L - 1);
         Files (Idx).Path_Len := L;
         Files (Idx).Is_Dir := False;
         Files (Idx).Mode := 8#644#;
         Files (Idx).Offset := BPos;
         Files (Idx).Length := Body_Text'Length;
         for C of Body_Text loop
            Blob (BPos) := CA.Byte (Character'Pos (C));
            BPos := BPos + 1;
         end loop;
      end Add_File;

      Out_B : Raw_Bytes_Ptr := new CA.Byte_Array (1 .. 65_536);
      Out_L : Natural := 0;
      Mk_Ok : Boolean := False;
   begin
      Ok := False;
      Add_Dir  (1, "cubit-release/");
      Add_Dir  (2, "cubit-release/docs/");
      Add_File (3, "cubit-release/docs/README.md", P1);
      Add_File (4, "cubit-release/docs/CHANGELOG.md", P2);
      Add_Dir  (5, "cubit-release/src/");
      Add_File (6, "cubit-release/src/main.adb", P3);
      Add_File (7, "cubit-release/src/manifest.ccl", P4);
      Add_Dir  (8, "cubit-release/assets/");
      Add_File (9, "cubit-release/assets/alloy.theme", P5);
      if Include_Hostile then
         Add_File (10, "../escape.sh", P6);
      end if;

      case Format is
         when CA.Fmt_TAR =>
            CA.Create_TAR (Files, Blob (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_TAR_GZ =>
            CA.Create_TAR_GZ (Files, Blob (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_ZIP =>
            CA.Create_ZIP (Files, Blob (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_ZST | CA.Fmt_TAR_ZST =>
            CA.Create_TAR_ZST (Files, Blob (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_Unknown =>
            Mk_Ok := False;
      end case;

      if Mk_Ok and then Out_L > 0 then
         Load_Bytes (M, Name, Out_B.all (1 .. Out_L), Ok);
         --  Select src/main.adb if present for rich code preview
         for K in 1 .. M.Node_Total loop
            if Node_Label (M.Nodes (K)) = "main.adb" then
               M.Selected_Node := K;
               exit;
            end if;
         end loop;
      end if;
      Free_Raw (Out_B);
   end Build_Real_Demo;

   procedure Create_Sample_Archive
     (M      : in out Studio_Archive;
      Name   : String;
      Format : CA.Archive_Format;
      Ok     : out Boolean)
   is
   begin
      Build_Real_Demo (M, Name, Format, Include_Hostile => False, Ok => Ok);
      if Ok then
         Set_Banner (M, "Created clean " & CA.Format_Name (Format) & " archive (" & Name & ")");
      end if;
   end Create_Sample_Archive;

   procedure Add_Text_File
     (M       : in out Studio_Archive;
      Path    : String;
      Content : String;
      Ok      : out Boolean)
   is
      Cur_N : constant Natural := M.Index.Entry_Count;
      Files : CA.Input_File_Array (1 .. Cur_N + 1);
      Blob  : Raw_Bytes_Ptr := new CA.Byte_Array (1 .. 65_536);
      BPos  : Positive := 1;
      Out_B : Raw_Bytes_Ptr := new CA.Byte_Array (1 .. 131_072);
      Out_L : Natural := 0;
      Mk_Ok : Boolean := False;
      Fmt   : constant CA.Archive_Format :=
        (if M.Index.Format = CA.Fmt_Unknown then CA.Fmt_ZIP else M.Index.Format);
      Keep  : Natural := 0;
   begin
      Ok := False;
      if M.Raw_Data /= null and then M.Raw_Len > 0 then
         for I in 1 .. Cur_N loop
            declare
               E : CA.Archive_Entry renames M.Index.Entries (I);
               P : constant String := CA.Entry_Path (E);
            begin
               Keep := Keep + 1;
               Files (Keep).Path (1 .. P'Length) := P;
               Files (Keep).Path_Len := P'Length;
               Files (Keep).Is_Dir := (E.Kind = CA.Kind_Directory);
               Files (Keep).Mode := E.Mode_Octal;
               Files (Keep).Offset := BPos;
               Files (Keep).Length := 0;
               if E.Kind = CA.Kind_File and then E.Safety = CA.Safe_OK and then E.Uncompressed_Size > 0 then
                  declare
                     Tmp : CA.Byte_Array (1 .. Natural'Min (16_384, Natural (E.Uncompressed_Size)));
                     TL  : Natural := 0;
                     St  : CA.Entry_Safety;
                     EOk : Boolean := False;
                  begin
                     CA.Extract_Entry (M.Raw_Data.all (1 .. M.Raw_Len), M.Policy, I, Tmp, TL, St, EOk);
                     if EOk and then BPos + TL - 1 <= Blob'Last then
                        Blob.all (BPos .. BPos + TL - 1) := Tmp (1 .. TL);
                        Files (Keep).Length := TL;
                        BPos := BPos + TL;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end if;

      --  Append the newly added file
      Keep := Keep + 1;
      declare
         L : constant Natural := Natural'Min (Path'Length, CA.MAX_PATH_LEN);
      begin
         Files (Keep).Path (1 .. L) := Path (Path'First .. Path'First + L - 1);
         Files (Keep).Path_Len := L;
         Files (Keep).Is_Dir := False;
         Files (Keep).Mode := 8#644#;
         Files (Keep).Offset := BPos;
         Files (Keep).Length := Content'Length;
         for C of Content loop
            exit when BPos > Blob'Last;
            Blob.all (BPos) := CA.Byte (Character'Pos (C));
            BPos := BPos + 1;
         end loop;
      end;

      --  Keep entries sorted lexicographically by safe path (with unsafe paths at the end)
      --  so newly added files land neatly under their parent folder in the tree!
      declare
         function Comes_Before (A, B : CA.Input_File) return Boolean is
            PA : constant String := A.Path (1 .. A.Path_Len);
            PB : constant String := B.Path (1 .. B.Path_Len);
            SA : constant Boolean := CA.Is_Path_Safe (PA);
            SB : constant Boolean := CA.Is_Path_Safe (PB);
         begin
            if SA /= SB then
               return SA;
            end if;
            return PA < PB;
         end Comes_Before;
      begin
         for I in 2 .. Keep loop
            declare
               Key : constant CA.Input_File := Files (I);
               J   : Natural := I - 1;
            begin
               while J >= 1 and then Comes_Before (Key, Files (J)) loop
                  Files (J + 1) := Files (J);
                  J := J - 1;
               end loop;
               Files (J + 1) := Key;
            end;
         end loop;
      end;

      case Fmt is
         when CA.Fmt_TAR =>
            CA.Create_TAR (Files (1 .. Keep), Blob.all (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_TAR_GZ =>
            CA.Create_TAR_GZ (Files (1 .. Keep), Blob.all (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_ZIP =>
            CA.Create_ZIP (Files (1 .. Keep), Blob.all (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_ZST | CA.Fmt_TAR_ZST =>
            CA.Create_TAR_ZST (Files (1 .. Keep), Blob.all (1 .. BPos - 1), Out_B.all, Out_L, Mk_Ok);
         when CA.Fmt_Unknown =>
            Mk_Ok := False;
      end case;

      if Mk_Ok and then Out_L > 0 then
         Load_Bytes (M, Name_Str (M), Out_B.all (1 .. Out_L), Ok);
         Set_Banner (M, "Added " & Path & " (" & Format_Bytes (Interfaces.Unsigned_64 (Content'Length)) & ")");
      end if;
      Free_Raw (Blob);
      Free_Raw (Out_B);
   end Add_Text_File;

   function Selected_Preview (M : Studio_Archive) return String is
   begin
      if M.Node_Total = 0 or else M.Selected_Node > M.Node_Total then
         return "(no entry selected)";
      end if;
      declare
         N : Tree_Node renames M.Nodes (M.Selected_Node);
      begin
         if N.Safety = CA.Blocked_Traversal then
            return "[BLOCKED BY TAR_ARCHIVES.CONFINED]" & ASCII.LF
              & "Path escapes destination root:" & ASCII.LF
              & "  " & Node_Full_Path (N) & ASCII.LF
              & "Extraction is refused automatically.";
         elsif N.Safety = CA.Skipped_Special then
            return "[SKIPPED SPECIAL ENTRY]" & ASCII.LF
              & "Symlink / device node skipped by safety policy.";
         elsif N.Is_Dir then
            return "Directory: " & Node_Full_Path (N) & ASCII.LF
              & "Total subtree size: " & Format_Bytes (N.Size_Bytes);
         elsif N.Entry_Idx in 1 .. M.Index.Entry_Count then
            declare
               E : CA.Archive_Entry renames M.Index.Entries (N.Entry_Idx);
            begin
               if E.Is_Text_Preview and then E.Preview_Len > 0 then
                  return CA.Entry_Preview (E);
               else
                  return "(binary payload, " & Format_Bytes (E.Uncompressed_Size) & ")";
               end if;
            end;
         else
            return "(empty)";
         end if;
      end;
   end Selected_Preview;

   procedure Initialize (M : in out Studio_Archive; Seed_Demo : Boolean := True) is
      Ok : Boolean := False;
   begin
      if M.Raw_Data /= null then
         Free_Raw (M.Raw_Data);
      end if;
      M.Policy := (others => <>);
      M.Filter_Text := [others => ' '];
      M.Filter_Len := 0;
      M.Format_Filter := 0;
      M.Work := Work_Idle;
      M.Progress_Pct := 100;
      Set_Dest (M, "@home/Downloads/cubit-release/");

      if Seed_Demo then
         Build_Real_Demo (M, "cubit-release-v0.9.tar.gz", CA.Fmt_TAR_GZ, Include_Hostile => True, Ok => Ok);
         pragma Unreferenced (Ok);
      else
         Set_Archive_Name (M, "(empty)");
         M.Node_Total := 0;
         M.Index := (others => <>);
         Set_Banner (M, "Ready - open or create a TAR, TAR.GZ, ZIP, or TAR.ZST archive");
      end if;
   end Initialize;
end Archives_Model;
