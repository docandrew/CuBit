------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for storage.app (APP-010.12).
------------------------------------------------------------------------------
pragma Ada_2022;
with System_Snapshots.Diff;

package body Storage_CCL is
   package SM  renames Storage_Model;
   package SSD renames System_Snapshots.Diff;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Write_Out (Text : String; Buf : out String; Len : out Natural) is
      L : constant Natural := Natural'Min (Text'Length, Buf'Length);
   begin
      Buf := [others => ' '];
      if L > 0 then
         Buf (Buf'First .. Buf'First + L - 1) := Text (Text'First .. Text'First + L - 1);
      end if;
      Len := L;
   end Write_Out;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function After_Prefix (S, Prefix : String) return String is
      F : Natural := S'First + Prefix'Length;
   begin
      while F <= S'Last and then S (F) = ' ' loop
         F := F + 1;
      end loop;
      if F > S'Last then
         return "";
      end if;
      return S (F .. S'Last);
   end After_Prefix;

   function Usage_Payload (M : SM.Storage_State) return String is
   begin
      return "volume=" & (if M.Volume_Idx = 1 then "NVMe0" else "NVMe1")
        & ";used=" & SM.Format_MB_GB (SM.Total_Used_MB (M))
        & ";free=" & SM.Format_MB_GB (SM.Free_MB (M))
        & ";storehouse=" & SM.Format_MB_GB (SM.Storehouse_Used_MB (M))
        & ";reclaimable=" & SM.Format_MB_GB (SM.Reclaimable_MB (M))
        & ";active_snapshot=" & Trim_Nat (Natural (M.Snaps (M.Active_Snap).Number));
   end Usage_Payload;

   procedure Dispatch
     (M        : in out SM.Storage_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
   begin
      Changed := False;
      if Request = "usage" or else Request = "storage.usage" then
         Write_Out (Usage_Payload (M), Response, Resp_Len);

      elsif Request = "scan" or else Request = "storage.scan" then
         SM.Start_Scan (M);
         while SM.Step_Scan (M) loop
            null;
         end loop;
         Changed := True;
         Write_Out ("ok " & SM.Status_Str (M), Response, Resp_Len);

      elsif Request = "snapshots" or else Request = "storage.snapshots" then
         declare
            Buf : String (1 .. 2048) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. M.Snap_Total loop
               Append (SSD.Summary_Line (M.Snaps (I), I = M.Active_Snap) & ASCII.LF);
            end loop;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Request = "diff" or else Request = "storage.diff" then
         Write_Out (SSD.Format_Diff (SM.Compute_Selected_Diff (M)), Response, Resp_Len);

      elsif Starts_With (Request, "record") or else Starts_With (Request, "storage.record") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "storage.record")
               then After_Prefix (Request, "storage.record")
               else After_Prefix (Request, "record"));
         begin
            SM.Record_Snapshot (M, Arg);
            Changed := True;
            Write_Out ("ok " & SM.Status_Str (M), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "rollback-plan") or else Starts_With (Request, "storage.rollback-plan") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "storage.rollback-plan")
               then After_Prefix (Request, "storage.rollback-plan")
               else After_Prefix (Request, "rollback-plan"));
            Tgt : SM.Snap_Index := 1;
         begin
            if Arg'Length > 0 then
               declare
                  N : Natural := 0;
               begin
                  for C of Arg loop
                     exit when C not in '0' .. '9';
                     N := N * 10 + (Character'Pos (C) - Character'Pos ('0'));
                  end loop;
                  if N >= 1 and then N <= M.Snap_Total then
                     Tgt := SM.Snap_Index (N);
                  end if;
               end;
            end if;
            Write_Out
              ("plan active=#" & Trim_Nat (Natural (M.Snaps (M.Active_Snap).Number))
               & " -> target=#" & Trim_Nat (Natural (M.Snaps (Tgt).Number)) & ASCII.LF
               & SSD.Format_Diff (SSD.Compare (M.Snaps (M.Active_Snap), M.Snaps (Tgt))),
               Response, Resp_Len);
         end;

      elsif Request = "storehouse" or else Request = "storage.storehouse" then
         declare
            Buf : String (1 .. 2048) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. M.Pkg_Total loop
               declare
                  P : SM.Storehouse_Pkg renames M.Pkgs (I);
               begin
                  Append
                    (SM.Pkg_Name (P) & " | " & SM.Pkg_Profile (P) & " | "
                     & SM.Short_Digest (P.Digest) & " | "
                     & SM.Format_MB_GB (P.Size_MB) & " | "
                     & SM.Pkg_GC_Label (P.GC_State) & ASCII.LF);
               end;
            end loop;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Request = "gc" or else Request = "storage.gc" then
         declare
            Freed, Removed : Natural := 0;
         begin
            SM.Run_Storehouse_GC (M, Freed, Removed);
            Changed := True;
            Write_Out
              ("ok freed=" & SM.Format_MB_GB (Freed) & " removed=" & Trim_Nat (Removed),
               Response, Resp_Len);
         end;

      elsif Request = "export-declarative" or else Request = "storage.export-declarative" then
         Write_Out (SM.Export_Selected_Declarative (M), Response, Resp_Len);

      else
         Write_Out ("err unknown op", Response, Resp_Len);
      end if;
   end Dispatch;
end Storage_CCL;
