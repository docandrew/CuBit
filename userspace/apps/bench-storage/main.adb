pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Memory_Loans;
with CuBit.Benchmark_Clock;
with CuBit.Timing_Histograms;
with Startup;

procedure Main is
   package Clock renames CuBit.Benchmark_Clock;
   package Timing renames CuBit.Timing_Histograms;
   package Loans renames CuBit.Memory_Loans;
   Path : constant String := "@nvme:0/cubit-latency.dat";
   Block_Bytes : constant := 4096;
   Block_Count : constant := 16;
   Samples : constant := 512;
   Rate : Unsigned_64;
   Loan : Loans.Buffer;
   Granted, OK : Boolean := False;

   function Run return Boolean is
      Buffer : String (1 .. Block_Bytes)
        with Import, Address => Loan.Base;
      Handle : File_Handle;
      Opened : Boolean := False;
      Msg : Message;
      Opening, Sequential, Random_Read, Overwrite, Flushed_Overwrite : Timing.Histogram;
      Positioned_Read : Timing.Histogram;
      Before, After : Unsigned_64;
      Seed : Unsigned_32 := 17;

      function Call (Request : Message) return Boolean is
      begin
         Msg := Request;
         Msg.tag := capCall (Startup.Filesystem, Msg, CuBit.Messages.Wait_Forever);
         return Msg.tag.label = REPLY_OK;
      end Call;

      function Call_Lent (Request : Message; Writable : Boolean) return Boolean is
      begin
         Msg := Request;
         Msg.tag := Loans.Call_Lending
           (Startup.Filesystem, Msg, Loan, Writable => Writable,
            Deadline => CuBit.Messages.Wait_Forever);
         return Msg.tag.label = REPLY_OK;
      end Call_Lent;

      function Close return Boolean is
         Success : constant Boolean := Call (Close_Request (Handle));
      begin
         Opened := False;
         return Success;
      end Close;

      procedure Put_Path is
      begin
         Buffer := [others => Character'Val (0)];
         Buffer (1 .. Path'Length) := Path;
      end Put_Path;

      function Fail (Why : String) return Boolean is
      begin
         debugPrint ("BENCH: FAIL storage " & Why & ASCII.LF);
         if Opened and then not Close then
            debugPrint ("BENCH: FAIL storage cleanup close" & ASCII.LF);
         end if;
         return False;
      end Fail;

      function Timed_Call
        (Request : Message; Writable : Boolean; H : in out Timing.Histogram)
        return Boolean is
         Success : Boolean;
      begin
         -- Message setup and checks are outside the interval.
         Msg := Request;
         Before := Clock.Read_Counter;
         Msg.tag := Loans.Call_Lending
           (Startup.Filesystem, Msg, Loan, Writable => Writable,
            Deadline => CuBit.Messages.Wait_Forever);
         After := Clock.Read_Counter;
         Success := Msg.tag.label = REPLY_OK and After >= Before;
         if Success then Timing.Add (H, After - Before); end if;
         return Success;
      end Timed_Call;
   begin
      Put_Path;
      -- Never overwrite an existing user's file, even outside the runner.
      if not Call_Lent (Open_Request
        (Path'Length, OPEN_CREATE or OPEN_EXCLUSIVE or OPEN_READ_WRITE), False)
      then return Fail ("exclusive create"); end if;
      Handle := File_Handle (Msg.words (0));
      Opened := True;
      for Block in 0 .. Block_Count - 1 loop
         Buffer := [others => Character'Val (65 + Block)];
         if not Call_Lent (Write_Request (Handle, Block_Bytes), False) or else
           Msg.words (0) /= Block_Bytes
         then return Fail ("initialize"); end if;
      end loop;
      if not Close then return Fail ("initial close"); end if;

      -- Repeated warm-path opens. Path publication and close are not timed.
      for I in 1 .. Samples + 32 loop
         Put_Path;
         if I <= 32 then
            OK := Call_Lent (Open_Request (Path'Length, OPEN_READ_WRITE), False);
         else
            OK := Timed_Call
              (Open_Request (Path'Length, OPEN_READ_WRITE), False, Opening);
         end if;
         if not OK then return Fail ("open"); end if;
         Handle := File_Handle (Msg.words (0));
         Opened := True;
         if not Close then return Fail ("close"); end if;
      end loop;
      Put_Path;
      if not Call_Lent (Open_Request (Path'Length, OPEN_READ_WRITE), False) then
         return Fail ("read/write open");
      end if;
      Handle := File_Handle (Msg.words (0));
      Opened := True;

      for Random_Order in Boolean loop
         for I in 1 .. Samples + 32 loop
            declare
               Block : Natural;
            begin
               Seed := Seed * 1664525 + 1013904223;
               Block := (if Random_Order then Natural (Shift_Right (Seed, 16) mod Block_Count)
                         else (I - 1) mod Block_Count);
               if not Call (Seek_Request
                 (Handle, Unsigned_64 (Block * Block_Bytes), From_Start))
               then return Fail ("seek"); end if;
               Buffer := [others => Character'Val (0)];
               if I <= 32 then
                  OK := Call_Lent (Read_Request (Handle, Block_Bytes), True);
               elsif Random_Order then
                  OK := Timed_Call (Read_Request (Handle, Block_Bytes), True, Random_Read);
               else
                  OK := Timed_Call (Read_Request (Handle, Block_Bytes), True, Sequential);
               end if;
               if not OK or else Msg.words (0) /= Block_Bytes then
                  return Fail ("read");
               end if;
               if (for some C of Buffer => C /= Character'Val (65 + Block)) then
                  return Fail ("read content");
               end if;
            end;
         end loop;
      end loop;

      for I in 1 .. Samples + 32 loop
         declare
            Block : Natural;
            Request : Message;
         begin
            Seed := Seed * 1664525 + 1013904223;
            Block := Natural (Shift_Right (Seed, 16) mod Block_Count);
            Buffer := [others => Character'Val (0)];
            Request := Read_At_Request
              (Handle, Block_Bytes, Unsigned_64 (Block * Block_Bytes));
            OK := (if I <= 32 then Call_Lent (Request, True)
                   else Timed_Call (Request, True, Positioned_Read));
            if not OK or else Msg.words (0) /= Block_Bytes or else
              (for some C of Buffer => C /= Character'Val (65 + Block))
            then return Fail ("positioned read"); end if;
         end;
      end loop;

      for I in 1 .. Samples + 32 loop
         if not Call (Seek_Request (Handle, 0, From_Start)) then
            return Fail ("overwrite seek");
         end if;
         Buffer := [others => 'Z'];
         if I <= 32 then
            OK := Call_Lent (Write_Request (Handle, Block_Bytes), False);
         else
            OK := Timed_Call (Write_Request (Handle, Block_Bytes), False, Overwrite);
         end if;
         if not OK or else Msg.words (0) /= Block_Bytes then
            return Fail ("overwrite");
         end if;
      end loop;
      --  Unlike ordinary write acknowledgement, include the filesystem's
      --  device-flush completion. This measures the guest flush contract, not
      --  power-loss recovery or physical-media timing under QEMU.
      for I in 1 .. Samples + 32 loop
         if not Call (Seek_Request (Handle, 0, From_Start)) then
            return Fail ("flushed overwrite seek");
         end if;
         Before := Clock.Read_Counter;
         if not Call_Lent (Write_Request (Handle, Block_Bytes), False) or else
           Msg.words (0) /= Block_Bytes
         then return Fail ("flushed overwrite"); end if;
         if not Call (Flush_Request (Handle)) then
            return Fail ("flush unsupported or failed");
         end if;
         After := Clock.Read_Counter;
         if After < Before then return Fail ("flush counter"); end if;
         if I > 32 then Timing.Add (Flushed_Overwrite, After - Before); end if;
      end loop;
      if not Call (Seek_Request (Handle, 0, From_Start)) then
         return Fail ("verify seek");
      end if;
      Buffer := [others => Character'Val (0)];
      if not Call_Lent (Read_Request (Handle, Block_Bytes), True) or else
        Msg.words (0) /= Block_Bytes or else (for some C of Buffer => C /= 'Z')
      then return Fail ("overwrite content"); end if;
      if not Close then return Fail ("final close"); end if;
      Clock.Report ("fs-open-existing", Opening);
      Clock.Report ("fs-read-4k-sequential-warm", Sequential);
      Clock.Report ("fs-read-4k-random-warm", Random_Read);
      Clock.Report ("fs-read-at-4k-random-warm", Positioned_Read);
      Clock.Report ("fs-write-4k-overwrite", Overwrite);
      Clock.Report ("fs-write-4k-overwrite-flush", Flushed_Overwrite);
      return True;
   end Run;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Clock.Calibrate (Rate);
   if Rate = 0 then
      debugPrint ("BENCH: FAIL storage calibration" & ASCII.LF); return;
   end if;
   Loans.Create_Mapped (1, Loan, Granted);
   if not Granted then
      debugPrint ("BENCH: FAIL storage grant" & ASCII.LF); return;
   end if;
   debugPrint ("STORAGE-BENCH: START samples=512 block_bytes=4096 working_set=65536" & ASCII.LF);
   OK := Run;
   Loans.Close (Loan);
   if OK then
      debugPrint ("STORAGE-BENCH: COMPLETE" & ASCII.LF);
   else
      debugPrint ("BENCH: FAIL storage run/revoke" & ASCII.LF);
   end if;
end Main;
