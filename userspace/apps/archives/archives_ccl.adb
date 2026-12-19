------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for Archive Manager (archives.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Archive;

package body Archives_CCL is
   package AM renames Archives_Model;
   package CA renames CuBit.Archive;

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

   function Progress_Payload (M : AM.Studio_Archive) return String is
      State_S : constant String :=
        (case M.Work is
            when AM.Work_Idle       => "idle",
            when AM.Work_Verifying  => "verifying",
            when AM.Work_Extracting => "extracting",
            when AM.Work_Creating   => "creating");
   begin
      return "archive=" & AM.Name_Str (M)
        & ";format=" & CA.Format_Name (M.Index.Format)
        & ";state=" & State_S
        & ";progress=" & Trim_Nat (M.Progress_Pct)
        & ";entries=" & Trim_Nat (M.Index.Entry_Count)
        & ";blocked=" & Trim_Nat (M.Index.Blocked_Count);
   end Progress_Payload;

   procedure Dispatch
     (M        : in out AM.Studio_Archive;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
   begin
      Changed := False;
      if Request = "list" or else Request = "archives.list" then
         declare
            Out_Buf : String (1 .. 2048) := [others => ' '];
            Pos     : Natural := 0;
            procedure Append (S : String) is
               Rem_Sp : constant Natural := Out_Buf'Length - Pos;
               L      : constant Natural := Natural'Min (S'Length, Rem_Sp);
            begin
               if L > 0 then
                  Out_Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. M.Index.Entry_Count loop
               declare
                  E : CA.Archive_Entry renames M.Index.Entries (I);
               begin
                  Append
                    (CA.Entry_Path (E) & " | "
                     & AM.Format_Bytes (E.Uncompressed_Size) & " | "
                     & CA.Method_Name (E.Method) & " | "
                     & CA.Safety_Label (E.Safety) & ASCII.LF);
               end;
            end loop;
            Write_Out (Out_Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Request = "inspect" or else Request = "archives.inspect" then
         Write_Out
           ("name=" & AM.Name_Str (M)
            & " format=" & CA.Format_Name (M.Index.Format)
            & " files=" & Trim_Nat (M.Index.File_Count)
            & " dirs=" & Trim_Nat (M.Index.Dir_Count)
            & " blocked=" & Trim_Nat (M.Index.Blocked_Count)
            & " uncompressed=" & AM.Format_Bytes (M.Index.Total_Uncompressed)
            & " compressed=" & AM.Format_Bytes (M.Index.Total_Compressed),
            Response, Resp_Len);

      elsif Request = "test" or else Request = "archives.test" then
         AM.Start_Verify (M);
         while AM.Step_Work (M, Chunk => 16) loop
            null;
         end loop;
         Changed := True;
         Write_Out ("ok " & AM.Banner_Str (M), Response, Resp_Len);

      elsif Starts_With (Request, "extract") or else Starts_With (Request, "archives.extract") then
         declare
            Arg  : constant String :=
              (if Starts_With (Request, "archives.extract")
               then After_Prefix (Request, "archives.extract")
               else After_Prefix (Request, "extract"));
            Dest : constant String := (if Arg'Length > 0 then Arg else "@home/Downloads/extracted/");
         begin
            AM.Start_Extract_Safe (M, Dest);
            while AM.Step_Work (M, Chunk => 16) loop
               null;
            end loop;
            Changed := True;
            Write_Out ("ok " & AM.Banner_Str (M), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "create") or else Starts_With (Request, "archives.create") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "archives.create")
               then After_Prefix (Request, "archives.create")
               else After_Prefix (Request, "create"));
            Fmt : CA.Archive_Format := CA.Fmt_ZIP;
            Nm  : constant String := (if Arg'Length > 0 then Arg else "bundle.zip");
            Ok  : Boolean := False;
         begin
            if Nm'Length >= 8 and then Nm (Nm'Last - 7 .. Nm'Last) = ".tar.zst" then
               Fmt := CA.Fmt_TAR_ZST;
            elsif Nm'Length >= 7 and then Nm (Nm'Last - 6 .. Nm'Last) = ".tar.gz" then
               Fmt := CA.Fmt_TAR_GZ;
            elsif Nm'Length >= 4 and then Nm (Nm'Last - 3 .. Nm'Last) = ".tar" then
               Fmt := CA.Fmt_TAR;
            else
               Fmt := CA.Fmt_ZIP;
            end if;
            AM.Create_Sample_Archive (M, Nm, Fmt, Ok);
            if Ok then
               Changed := True;
               Write_Out ("ok created " & Nm & " (" & CA.Format_Name (Fmt) & ")", Response, Resp_Len);
            else
               Write_Out ("err create failed", Response, Resp_Len);
            end if;
         end;

      elsif Starts_With (Request, "add ") or else Starts_With (Request, "archives.add ") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "archives.add ")
               then After_Prefix (Request, "archives.add")
               else After_Prefix (Request, "add"));
            Ok  : Boolean := False;
         begin
            if Arg'Length = 0 then
               Write_Out ("err path required", Response, Resp_Len);
            else
               AM.Add_Text_File (M, Arg, "# Added via CCL RPC" & ASCII.LF, Ok);
               if Ok then
                  Changed := True;
                  Write_Out ("ok added " & Arg, Response, Resp_Len);
               else
                  Write_Out ("err add failed", Response, Resp_Len);
               end if;
            end if;
         end;

      elsif Starts_With (Request, "filter") or else Starts_With (Request, "archives.filter") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "archives.filter")
               then After_Prefix (Request, "archives.filter")
               else After_Prefix (Request, "filter"));
         begin
            AM.Set_Filter (M, Arg);
            Changed := True;
            Write_Out ("ok matches=" & Trim_Nat (M.Node_Total), Response, Resp_Len);
         end;

      elsif Request = "status" or else Request = "archives.status" then
         Write_Out (Progress_Payload (M), Response, Resp_Len);

      else
         Write_Out ("err unknown op", Response, Resp_Len);
      end if;
   end Dispatch;
end Archives_CCL;
