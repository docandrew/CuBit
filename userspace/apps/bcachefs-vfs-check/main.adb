------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  End-to-end M3 VFS acceptance test exercising @nvme:1 through
--  filesystem.svc -> bcachefs.svc (CuBit.Volume_Backend_Protocol).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Console_Route;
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
   package VD  renames CuBit.Volume_Descriptions;

   use type VD.Volume_Kind, FS.Wait_Result, FQ.Queues.Token,
            F.Open_Options, Fnd.Milliseconds;

   Vol_Path       : constant String := "@nvme:1/";
   Hello_Path     : constant String := "@nvme:1/hello.txt";
   Write_Path     : constant String := "@nvme:1/vfs-test.txt";
   Expected_Hello : constant String := "Hello from CuBit bcachefs Stage 2!" & LF;
   Payload_Bytes  : constant Natural := 12_288; -- 3 x 4 KiB blocks (> 8 KiB)

   type Payload_Array is array (0 .. Payload_Bytes - 1) of Unsigned_8;

   Max_Wait_Ms        : constant Fnd.Milliseconds := 30_000;
   Initial_Backoff_Ms : constant Fnd.Milliseconds := 50;
   Max_Backoff_Ms     : constant Fnd.Milliseconds := 500;

   Sess        : FS.Session;
   Opened      : Boolean := False;
   Started     : Boolean := False;
   Start_Ms    : Fnd.Milliseconds := 0;
   Next_Try_Ms : Fnd.Milliseconds := 0;
   Backoff_Ms  : Fnd.Milliseconds := Initial_Backoff_Ms;
   Failures    : Natural := 0;
   Checks      : Natural := 0;

   procedure Check (Cond : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failures := Failures + 1;
         debugPrint ("BCACHEFS-VFS: FAIL " & What & LF);
      else
         debugPrint ("BCACHEFS-VFS: OK " & What & LF);
      end if;
   end Check;

   procedure Do_Req
     (Req : FQ.Request;
      Ans : out FQ.Answer;
      OK  : out Boolean)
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
         FS.Wait_Answer (Sess, CuBit.Messages.Deadline_After (10_000), W);
         if W /= FS.Answer_Waiting then
            return;
         end if;
      end loop;
   end Do_Req;

   procedure Put_Str (Text : String; Offset : Unsigned_64 := 0) is
      --  SEC-025: own write into client-owned transfer arena region before Submit.
      Dst : String (1 .. Text'Length)
        with Import, Address => FS.Arena (Sess) + Storage_Offset (Offset);
   begin
      Dst := Text;
   end Put_Str;

   function Pattern_Byte (Index : Natural) return Unsigned_8 is
     (Unsigned_8 (((Index * 37) + (Index / 256) * 13 + 91) mod 256));

   procedure Run_Post_Mount_Checks (Hello_Handle : Unsigned_64) is
      Ans : FQ.Answer;
      OK  : Boolean;
   begin
      --  1. Read @nvme:1/hello.txt through filesystem.svc and verify exact bytes.
      declare
         Got_Buf : String (1 .. Expected_Hello'Length) := [others => NUL];
      begin
         Do_Req ((Operation    => FQ.Queue_Read_At,
                  Handle       => Hello_Handle,
                  Position     => 0,
                  Arena_Offset => 0,
                  Length       => Expected_Hello'Length,
                  others       => <>),
                 Ans, OK);
         if OK and then Ans.Status = F.REPLY_OK
           and then Ans.Value = Expected_Hello'Length
         then
            declare
               --  SEC-025: single-read snapshot from shared filesystem session arena.
               Shared : String (1 .. Expected_Hello'Length)
                 with Import, Address => FS.Arena (Sess);
            begin
               Got_Buf := Shared;
            end;
         end if;
         Check (OK and then Ans.Status = F.REPLY_OK
                and then Ans.Value = Expected_Hello'Length
                and then Got_Buf = Expected_Hello,
                "read @nvme:1/hello.txt matches Stage 2 payload");
         Do_Req ((Operation => FQ.Queue_Close, Handle => Hello_Handle, others => <>),
                 Ans, OK);
         Check (OK and then Ans.Status = F.REPLY_OK, "close hello.txt");
      end;

      --  2. Verify Describe_Volume reports CuBit.Volume_Descriptions.Bcachefs.
      Put_Str (Vol_Path);
      Do_Req ((Operation    => FQ.Queue_Describe_Volume,
               Arena_Offset => 0,
               Position     => Vol_Path'Length,
               Length       => FS.Arena_Bytes (Sess),
               others       => <>),
              Ans, OK);
      declare
         Desc   : VD.Description;
         Dec_OK : Boolean := False;
      begin
         if OK and then Ans.Status = F.REPLY_OK
           and then Ans.Value = VD.Record_Bytes
         then
            declare
               --  SEC-025: single-read snapshot from shared filesystem session arena.
               Shared : VD.Record_Image with Import, Address => FS.Arena (Sess);
               Local  : constant VD.Record_Image := Shared;
            begin
               VD.Decode (Local, Desc, Dec_OK);
            end;
         end if;
         Check (Dec_OK and then Desc.Kind = VD.Bcachefs,
                "Describe_Volume reports Bcachefs");
      end;

      --  3. Create & write @nvme:1/vfs-test.txt (>= 8 KiB multi-block payload),
      --     flush, close, reopen read-only, read back and verify exact equality.
      Put_Str (Write_Path);
      Do_Req ((Operation    => FQ.Queue_Open,
               Arena_Offset => 0,
               Length       => Write_Path'Length,
               Options      => Unsigned_32 (F.OPEN_CREATE or F.OPEN_READ_WRITE),
               others       => <>),
              Ans, OK);
      Check (OK and then Ans.Status = F.REPLY_OK and then Ans.Value /= 0,
             "create/open @nvme:1/vfs-test.txt");

      if OK and then Ans.Status = F.REPLY_OK and then Ans.Value /= 0 then
         declare
            W_Handle : constant Unsigned_64 := Ans.Value;
         begin
            declare
               --  SEC-025: own write into client transfer arena before Queue_Write_At.
               Dst : Payload_Array
                 with Import, Address => FS.Arena (Sess);
            begin
               for I in 0 .. Payload_Bytes - 1 loop
                  Dst (I) := Pattern_Byte (I);
               end loop;
            end;

            Do_Req ((Operation    => FQ.Queue_Write_At,
                     Handle       => W_Handle,
                     Position     => 0,
                     Arena_Offset => 0,
                     Length       => Unsigned_64 (Payload_Bytes),
                     others       => <>),
                    Ans, OK);
            Check (OK and then Ans.Status = F.REPLY_OK
                   and then Ans.Value = Unsigned_64 (Payload_Bytes),
                   "write 12288 bytes to @nvme:1/vfs-test.txt");

            Do_Req ((Operation => FQ.Queue_Flush, Handle => W_Handle, others => <>),
                    Ans, OK);
            Check (OK and then Ans.Status = F.REPLY_OK,
                   "OP_FLUSH_FILE on @nvme:1/vfs-test.txt");

            Do_Req ((Operation => FQ.Queue_Close, Handle => W_Handle, others => <>),
                    Ans, OK);
            Check (OK and then Ans.Status = F.REPLY_OK,
                   "close writable @nvme:1/vfs-test.txt");
         end;

         Put_Str (Write_Path);
         Do_Req ((Operation    => FQ.Queue_Open,
                  Arena_Offset => 0,
                  Length       => Write_Path'Length,
                  Options      => Unsigned_32 (F.OPEN_READ_ONLY),
                  others       => <>),
                 Ans, OK);
         Check (OK and then Ans.Status = F.REPLY_OK
                and then Ans.Value /= 0
                and then Ans.Spare = Unsigned_64 (Payload_Bytes),
                "reopen @nvme:1/vfs-test.txt OPEN_READ_ONLY");

         if OK and then Ans.Status = F.REPLY_OK and then Ans.Value /= 0 then
            declare
               R_Handle : constant Unsigned_64 := Ans.Value;
               Read_Buf : Payload_Array := [others => 0];
               Match_OK : Boolean := False;
            begin
               Do_Req ((Operation    => FQ.Queue_Read_At,
                        Handle       => R_Handle,
                        Position     => 0,
                        Arena_Offset => 0,
                        Length       => Unsigned_64 (Payload_Bytes),
                        others       => <>),
                       Ans, OK);
               if OK and then Ans.Status = F.REPLY_OK
                 and then Ans.Value = Unsigned_64 (Payload_Bytes)
               then
                  declare
                     --  SEC-025: single-read snapshot from shared filesystem session arena.
                     Shared : Payload_Array
                       with Import, Address => FS.Arena (Sess);
                  begin
                     Read_Buf := Shared;
                  end;
                  Match_OK := True;
                  for I in 0 .. Payload_Bytes - 1 loop
                     if Read_Buf (I) /= Pattern_Byte (I) then
                        Match_OK := False;
                        exit;
                     end if;
                  end loop;
               end if;
               Check (Match_OK, "readback of 12288 bytes matches byte-for-byte");

               Do_Req ((Operation => FQ.Queue_Close, Handle => R_Handle, others => <>),
                       Ans, OK);
               Check (OK and then Ans.Status = F.REPLY_OK,
                      "close read-only @nvme:1/vfs-test.txt");
            end;
         end if;
      end if;

      if Failures = 0 then
         debugPrint ("BCACHEFS-VFS: PASS" & Natural'Image (Checks) & " checks" & LF);
      else
         debugPrint ("BCACHEFS-VFS: FAIL" & Natural'Image (Failures) & " of"
                     & Natural'Image (Checks) & LF);
      end if;
   end Run_Post_Mount_Checks;

   procedure Init_Check (OK : out Boolean) is
   begin
      FS.Open (Sess, Startup.Filesystem, 16, Opened);
      if not Opened then
         debugPrint ("BCACHEFS-VFS: FAIL open filesystem queue session" & LF);
         OK := False;
         return;
      end if;
      debugPrint ("BCACHEFS-VFS: waiting for @nvme:1 (bcachefs.svc)" & LF);
      OK := True;
   end Init_Check;

   procedure Step_Check
     (Now  : Fnd.Milliseconds;
      Done : in out Boolean)
   is
      Ans : FQ.Answer;
      OK  : Boolean;
   begin
      if not Started then
         Started := True;
         Start_Ms := Now;
         Next_Try_Ms := Now;
      end if;

      if Now < Next_Try_Ms then
         return;
      end if;

      Put_Str (Hello_Path);
      Do_Req ((Operation    => FQ.Queue_Open,
               Arena_Offset => 0,
               Length       => Hello_Path'Length,
               Options      => Unsigned_32 (F.OPEN_READ_ONLY),
               others       => <>),
              Ans, OK);

      if OK and then Ans.Status = F.REPLY_OK and then Ans.Value /= 0 then
         Check (Ans.Spare = Expected_Hello'Length,
                "open @nvme:1/hello.txt (size matches)");
         Run_Post_Mount_Checks (Ans.Value);
         Done := True;
         return;
      end if;

      if OK and then Ans.Status = F.REPLY_ACCESS_DENIED then
         debugPrint ("BCACHEFS-VFS: FAIL access denied opening @nvme:1/hello.txt" & LF);
         Done := True;
         return;
      end if;

      if Now - Start_Ms >= Max_Wait_Ms then
         debugPrint ("BCACHEFS-VFS: FAIL timeout waiting for @nvme:1/hello.txt status="
                     & Unsigned_32'Image (Ans.Status) & LF);
         Done := True;
         return;
      end if;

      Next_Try_Ms := Now + Backoff_Ms;
      if Backoff_Ms < Max_Backoff_Ms then
         Backoff_Ms := Fnd.Milliseconds'Min (Max_Backoff_Ms, Backoff_Ms * 2);
      end if;
   end Step_Check;

   function Next_Try_Deadline (Now : Fnd.Milliseconds) return Fnd.Milliseconds is
     (if Next_Try_Ms > Now then Next_Try_Ms else Now + Initial_Backoff_Ms);

   procedure Quiesce_Check is
   begin
      if Opened then
         FS.Close (Sess);
         Opened := False;
      end if;
      CuBit.Console_Route.Flush;
   end Quiesce_Check;

   package Bcachefs_Vfs_Check_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Max_Carried_Handles       => 0,
      Init                      => Init_Check,
      Step                      => Step_Check,
      Next_Deadline             => Next_Try_Deadline,
      Quiesce                   => Quiesce_Check);

begin
   Bcachefs_Vfs_Check_App.Run;
end main;
