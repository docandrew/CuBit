------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Live CuBit OS end-to-end verification of @vmhost over VirtIO-9P.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Console_Route;
with CuBit.Directory_Pages;
with CuBit.File_Access;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Volume_Descriptions;
with Startup;

procedure main is
   use ASCII;
   package FQ  renames CuBit.Filesystem_Queues;
   package FS  renames CuBit.Filesystem_Sessions;
   package F   renames CuBit.Filesystems;
   package Fnd renames CuBit.Foundation;
   package DP  renames CuBit.Directory_Pages;
   package VD  renames CuBit.Volume_Descriptions;
   package FA  renames CuBit.File_Access;

   use type VD.Volume_Kind, FS.Wait_Result, FQ.Queues.Token;

   Sess     : FS.Session;
   Opened   : Boolean := False;
   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Cond : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failures := Failures + 1;
         debugPrint ("VMHOST_CHECK: FAIL " & What & LF);
      else
         debugPrint ("VMHOST_CHECK: OK " & What & LF);
      end if;
   end Check;

   procedure Do_Req
     (Req  : FQ.Request;
      Ans  : out FQ.Answer;
      OK   : out Boolean)
   is
      Tag  : FS.Token;
      Comp : FQ.Queues.Completion;
      W    : FS.Wait_Result;
      Got  : Boolean;
   begin
      Ans := (others => <>);
      OK := False;
      FS.Submit (Sess, Req, Tag);
      loop
         FS.Reap (Sess, Comp, Got);
         if Got and then Comp.Tag = Tag then
            Ans := Comp.Answer;
            OK := True;
            return;
         end if;
         FS.Wait_Answer (Sess, CuBit.Messages.Deadline_After (5_000), W);
         if W /= FS.Answer_Waiting then
            return;
         end if;
      end loop;
   end Do_Req;

   procedure Put_Str (Text : String; Offset : Unsigned_64 := 0) is
      Dst : String (1 .. Text'Length)
        with Import, Address => FS.Arena (Sess) + Storage_Offset (Offset);
   begin
      Dst := Text;
   end Put_Str;

   procedure Run_Checks
     (Now  : Fnd.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
      Ans : FQ.Answer;
      OK  : Boolean;
   begin
      Done := True;
      debugPrint ("VMHOST_CHECK: starting" & LF);

      FS.Open (Sess, Startup.Filesystem, 16, Opened);
      Check (Opened, "open filesystem queue session");
      if not Opened then
         debugPrint ("VMHOST_CHECK: FAIL aborting" & LF);
         return;
      end if;

   --  1. List places -> must contain @vmhost/
   Do_Req ((Operation => FQ.Queue_List_Places, Arena_Offset => 0,
            Length => FS.Arena_Bytes (Sess), others => <>), Ans, OK);
   declare
      Found_Vmhost : Boolean := False;
      Count        : Natural := 0;
   begin
      if OK and then Ans.Status = F.REPLY_OK and then Ans.Value > 0 then
         Count := Natural'Min (Natural (Ans.Value), FA.Maximum_Entries);
         declare
            Raw : FA.Wire_Bytes (1 .. Count * FA.Wire_Entry_Bytes)
              with Import, Address => FS.Arena (Sess);
            Pol : FA.Policy;
            Dec_OK : Boolean;
         begin
            FA.Decode (Raw, Pol, Dec_OK);
            if Dec_OK then
               Found_Vmhost := FA.Allows (Pol, "@vmhost/hello.txt", [FA.Read_Objects => True, others => False]);
            end if;
         end;
      end if;
      Check (OK and then Ans.Status = F.REPLY_OK and then Found_Vmhost,
             "Queue_List_Places exposes @vmhost/");
   end;

   --  2. Describe volume -> VirtIO_9P + Read_Only
   Put_Str ("@vmhost/");
   Do_Req ((Operation => FQ.Queue_Describe_Volume, Arena_Offset => 0,
            Position => 8, Length => FS.Arena_Bytes (Sess), others => <>), Ans, OK);
   declare
      Desc   : VD.Description;
      Dec_OK : Boolean := False;
   begin
      if OK and then Ans.Status = F.REPLY_OK and then Ans.Value = VD.Record_Bytes then
         declare
            Img : VD.Record_Image with Import, Address => FS.Arena (Sess);
         begin
            VD.Decode (Img, Desc, Dec_OK);
         end;
      end if;
      Check (Dec_OK and then Desc.Kind = VD.VirtIO_9P
             and then (Desc.Flags and VD.Read_Only) /= 0,
             "Queue_Describe_Volume returns VirtIO_9P Read_Only");
   end;

   --  3. Open and list @vmhost/ directory (with metadata)
   Put_Str ("@vmhost/");
   Do_Req ((Operation => FQ.Queue_Open_Directory, Arena_Offset => 0, Length => 8, others => <>),
           Ans, OK);
   Check (OK and then Ans.Status = F.REPLY_OK, "Queue_Open_Directory @vmhost/");
   if OK and then Ans.Status = F.REPLY_OK then
      declare
         Dir_H       : constant Unsigned_64 := Ans.Value;
         Saw_Hello   : Boolean := False;
         Hello_Size  : Unsigned_64 := 0;
         Saw_Music   : Boolean := False;
         Saw_Symlink : Boolean := False;
      begin
         loop
            Do_Req ((Operation => FQ.Queue_Read_Directory, Handle => Dir_H,
                     Arena_Offset => 0, Length => F.DIRECTORY_PAGE_BYTES,
                     Options => FQ.Directory_Metadata, others => <>), Ans, OK);
            exit when not OK or else Ans.Status /= F.REPLY_OK or else Ans.Value = 0;
            declare
               Shared : DP.Page with Import, Address => FS.Arena (Sess);
               Page   : constant DP.Page := Shared;
               Valid  : Boolean;
               Count  : DP.Entry_Count;
               Used   : DP.Used_Bytes;
               Ended  : Boolean;
               Resume : Unsigned_64;
               Stamp  : Unsigned_64;
               Off    : Natural := DP.Header_Bytes;
               Next_O : Natural;
               Facts  : DP.Facts;
               Name   : DP.Name_Bytes;
               Nlen   : DP.Name_Length;
               Got    : Boolean;
            begin
               DP.Check (Page, Valid, Count, Used, Ended, Resume, Stamp);
               exit when not Valid;
               for I in 1 .. Count loop
                  DP.Get (Page, Off, Used, Facts, Name, Nlen, Next_O, Got);
                  exit when not Got;
                  Off := Next_O;
                  declare
                     S : String (1 .. Nlen);
                  begin
                     for K in 1 .. Nlen loop
                        S (K) := Character'Val (Name (K));
                     end loop;
                     if S = "hello.txt" then
                        Saw_Hello := True;
                        Hello_Size := Facts.Size;
                     elsif S = "music" and then Facts.Kind = DP.Kind_Directory then
                        Saw_Music := True;
                     elsif S = "symlink_escape" then
                        Saw_Symlink := True;
                     end if;
                  end;
               end loop;
               exit when Ended;
            end;
         end loop;
         Check (Saw_Hello and then Hello_Size = 40, "readdir sees hello.txt with size 40");
         Check (Saw_Music, "readdir sees music/ directory");
         Check (not Saw_Symlink, "readdir hides symlink_escape");
         Do_Req ((Operation => FQ.Queue_Close_Directory, Handle => Dir_H, others => <>), Ans, OK);
      end;
   end if;

   --  4. Read @vmhost/hello.txt byte-for-byte
   declare
      Expected : constant String := "Hello from host @vmhost over VirtIO-9P!" & LF;
      Path     : constant String := "@vmhost/hello.txt";
   begin
      Put_Str (Path);
      Do_Req ((Operation => FQ.Queue_Open, Arena_Offset => 0, Length => Path'Length,
               Options => Unsigned_32 (F.OPEN_READ_ONLY), others => <>), Ans, OK);
      Check (OK and then Ans.Status = F.REPLY_OK and then Ans.Spare = Expected'Length,
             "open @vmhost/hello.txt");
      if OK and then Ans.Status = F.REPLY_OK then
         declare
            H : constant Unsigned_64 := Ans.Value;
         begin
            Do_Req ((Operation => FQ.Queue_Read_At, Handle => H, Position => 0,
                     Arena_Offset => 0, Length => Expected'Length, others => <>), Ans, OK);
            declare
               Got_Str : String (1 .. Expected'Length)
                 with Import, Address => FS.Arena (Sess);
            begin
               Check (OK and then Ans.Status = F.REPLY_OK
                      and then Ans.Value = Expected'Length
                      and then Got_Str = Expected,
                      "read @vmhost/hello.txt matches byte-for-byte");
            end;
            Do_Req ((Operation => FQ.Queue_Close, Handle => H, others => <>), Ans, OK);
         end;
      end if;
   end;

   --  5. Read multi-chunk 163,840-byte binary file @vmhost/music/track01.mp3
   declare
      Total_Size : constant Unsigned_64 := 163_840;
      Path       : constant String := "@vmhost/music/track01.mp3";
   begin
      Put_Str (Path);
      Do_Req ((Operation => FQ.Queue_Open, Arena_Offset => 0, Length => Path'Length,
               Options => Unsigned_32 (F.OPEN_READ_ONLY), others => <>), Ans, OK);
      Check (OK and then Ans.Status = F.REPLY_OK and then Ans.Spare = Total_Size,
             "open @vmhost/music/track01.mp3 (160 KiB)");
      if OK and then Ans.Status = F.REPLY_OK then
         declare
            H         : constant Unsigned_64 := Ans.Value;
            Pos       : Unsigned_64 := 0;
            Match_OK  : Boolean := True;
            Chunk_Req : constant Unsigned_64 := 32_768;
         begin
            while Pos < Total_Size loop
               Do_Req ((Operation => FQ.Queue_Read_At, Handle => H, Position => Pos,
                        Arena_Offset => 0, Length => Chunk_Req, others => <>), Ans, OK);
               if not OK or else Ans.Status /= F.REPLY_OK or else Ans.Value = 0 then
                  Match_OK := False;
                  exit;
               end if;
               declare
                  N   : constant Natural := Natural (Ans.Value);
                  Buf : array (0 .. N - 1) of Unsigned_8
                    with Import, Address => FS.Arena (Sess);
               begin
                  for I in 0 .. N - 1 loop
                     if Buf (I) /= Unsigned_8 (((Pos + Unsigned_64 (I)) * 31 + 7) and 16#FF#) then
                        Match_OK := False;
                        exit;
                     end if;
                  end loop;
               end;
               exit when not Match_OK;
               Pos := Pos + Ans.Value;
            end loop;
            Check (Match_OK and then Pos = Total_Size,
                   "multi-chunk read of 160 KiB MP3 payload byte-exact");
            Do_Req ((Operation => FQ.Queue_Close, Handle => H, others => <>), Ans, OK);
         end;
      end if;
   end;

   --  6. Write attempt on read-only @vmhost must return REPLY_READ_ONLY
   declare
      Path : constant String := "@vmhost/hello.txt";
   begin
      Put_Str (Path);
      Do_Req ((Operation => FQ.Queue_Open, Arena_Offset => 0, Length => Path'Length,
               Options => Unsigned_32 (F.OPEN_WRITE_ONLY), others => <>), Ans, OK);
      Check (OK and then Ans.Status = F.REPLY_READ_ONLY,
             "write open on read-only @vmhost returns REPLY_READ_ONLY");
   end;

   --  7. Symlink open must be refused
   declare
      Path : constant String := "@vmhost/symlink_escape";
   begin
      Put_Str (Path);
      Do_Req ((Operation => FQ.Queue_Open, Arena_Offset => 0, Length => Path'Length,
               Options => Unsigned_32 (F.OPEN_READ_ONLY), others => <>), Ans, OK);
      Check (OK and then Ans.Status /= F.REPLY_OK,
             "symlink open on @vmhost refused");
   end;

   if Failures = 0 then
      debugPrint ("VMHOST_CHECK: PASS" & Natural'Image (Checks) & " checks" & LF);
   else
      debugPrint ("VMHOST_CHECK: FAIL" & Natural'Image (Failures) & " of" &
                  Natural'Image (Checks) & LF);
   end if;
   end Run_Checks;

   procedure Quiesce_Check is
   begin
      if Opened then
         FS.Close (Sess);
         Opened := False;
      end if;
      CuBit.Console_Route.Flush;
   end Quiesce_Check;

   package Vmhost_Check_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Max_Carried_Handles       => 0,
      Step                      => Run_Checks,
      Quiesce                   => Quiesce_Check);

begin
   Vmhost_Check_App.Run;
end main;
