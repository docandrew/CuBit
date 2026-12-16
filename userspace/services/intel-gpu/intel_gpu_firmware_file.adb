with CuBit.Messages;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Filesystems;
with CuBit.Memory_Loans;
with Intel_GPU_Firmware_Reader;
with CuBit.Monotonic;
with CuBit.Process_Calls;
package body Intel_GPU_Firmware_File is
   use Interfaces;
   use CuBit.Messages;
   use type System.Address;
   use type Intel_GPU_Firmware_Reader.Read_Status;
   Attempted : Boolean := False;
   Loan : CuBit.Memory_Loans.Buffer;
   Saved_Header : Intel_GPU_Firmware.CSS_Header := [others => 0];
   Saved_Header_Read : Boolean := False;
   function Header_Read return Boolean is (Saved_Header_Read);
   function Last_Header return Intel_GPU_Firmware.CSS_Header is (Saved_Header);
   procedure Load
     (Filesystem : CuBit.Handles.Endpoint; Path : String; Address : out System.Address;
      Bytes : out Unsigned_64; Plan : out Intel_GPU_Firmware.Layout;
      Status : out Load_Status)
   is
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Failed : Boolean := False;
      Granted : Boolean;
      Raw, File_Bytes : Unsigned_64;
      Handle : CuBit.Filesystems.File_Handle := CuBit.Filesystems.INVALID_FILE_HANDLE;
      Request : Message;
      Open_Tag, Close_Tag : MessageTag := NULL_TAG;
      Open_Info : CuBit.Filesystems.Open_Reply;
      Transport_OK : Boolean := False;
      Open_OK, Close_OK : Boolean := False;
      Read_Result : Intel_GPU_Firmware_Reader.Read_Status;
      Candidate : Intel_GPU_Firmware.Layout;
      Metadata_Matches : Boolean := False;
      procedure Exchange
        (Msg : in out Message; Tag : out MessageTag; OK : out Boolean;
         Lend : Boolean := False; Writable : Boolean := False) is
         Now, Limit : Unsigned_64;
      begin
         Tag := NULL_TAG;
         OK := False;
         if Failed then return; end if;
         Now := CuBit.Monotonic.Milliseconds;
         if Now < Started or else Now - Started >= 30_000 then
            Failed := True; return;
         end if;
         Limit := (if Started > Unsigned_64'Last - 30_000 then Unsigned_64'Last else Started + 30_000);
         if Lend then
            Tag := CuBit.Memory_Loans.Call_Lending (Filesystem, Msg, Loan, Writable => Writable, Deadline => Limit);
         else
            Tag := capCall (Filesystem, Msg, Limit);
         end if;
         if Tag = NULL_TAG then
            Failed := True; return;
         end if;
         OK := True;
      end Exchange;
      procedure Read_At
        (Offset : Unsigned_64;
         Destination : out Intel_GPU_Firmware_Reader.Byte_Array;
         Count : out Unsigned_64; Success : out Boolean)
      is
         Msg : Message := CuBit.Filesystems.Read_At_Request
           (Handle, Unsigned_64 (Destination'Length), Offset);
         Read_Tag : MessageTag;
         Sent_OK : Boolean;
      begin
         Count := 0;
         Success := False;
         Exchange (Msg, Read_Tag, Sent_OK, Lend => True, Writable => True);
         if not Sent_OK then return; end if;
         CuBit.Filesystems.Decode_Transfer_Reply
           (Read_Tag, Msg, Unsigned_64 (Destination'Length), Count, Success);
         if not Success then return; end if;
         declare
            Scratch : Intel_GPU_Firmware_Reader.Byte_Array (0 .. 4095)
              with Import, Address => Loan.Base;
         begin
            for Index in 1 .. Natural (Count) loop
               Destination (Destination'First + Index - 1) := Scratch (Index - 1);
            end loop;
         end;
      end Read_At;
      procedure Read_File is new Intel_GPU_Firmware_Reader.Load (Read_At);
   begin
      Address := System.Null_Address; Bytes := 0; Plan := (others => <>);
      Status := Already_Attempted;
      if Attempted then return; end if;
      Attempted := True;
      if Path'Length = 0 or else Path'Length > 4096 then
         Status := Open_Failed; return;
      end if;
      Raw := CuBit.Process_Calls.Grow_Heap (Intel_GPU_Firmware_Reader.Maximum_Blob_Bytes);
      if Raw = Unsigned_64'Last or else Raw = 0 or else
        Raw > Unsigned_64'Last - Intel_GPU_Firmware_Reader.Maximum_Blob_Bytes
      then Status := Allocation_Failed; return; end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Granted);
      if not Granted then Status := Grant_Failed; return; end if;
      declare
         Scratch : Intel_GPU_Firmware_Reader.Byte_Array (0 .. 4095)
           with Import, Address => Loan.Base;
      begin
         Scratch := [others => 0];
         for Index in Path'Range loop
            Scratch (Index - Path'First) := Character'Pos (Path (Index));
         end loop;
      end;
      Request := CuBit.Filesystems.Open_Request (Path'Length);
      Status := Open_Failed;
      Exchange (Request, Open_Tag, Transport_OK, Lend => True, Writable => False);
      if Transport_OK then
         CuBit.Filesystems.Decode_Open_Reply (Open_Tag, Request, Open_Info, Open_OK);
      end if;
      if Open_OK then
         Handle := Open_Info.Handle;
         File_Bytes := Open_Info.Size_Bytes;
         declare
            Buffer : Intel_GPU_Firmware_Reader.Byte_Array
              (0 .. Intel_GPU_Firmware_Reader.Maximum_Blob_Bytes - 1)
              with Import, Address => To_Address (Integer_Address (Raw));
            Header : Intel_GPU_Firmware.CSS_Header;
         begin
            Read_File (File_Bytes, Buffer, Read_Result, Candidate);
            if Read_Result = Intel_GPU_Firmware_Reader.Loaded then
               for Index in Header'Range loop
                  Header (Index) := Buffer (Index);
               end loop;
               Metadata_Matches := Intel_GPU_Firmware.Matches_Selected_ADLN_GuC
                 (Header, File_Bytes);
               Saved_Header := Header; Saved_Header_Read := True;
            end if;
         end;
         Status := Contents_Rejected;
         if not Failed then
            Request := CuBit.Filesystems.Close_Request (Handle);
            Exchange (Request, Close_Tag, Transport_OK);
            if Transport_OK then
               CuBit.Filesystems.Decode_OK_Reply (Close_Tag, Request, Close_OK);
            end if;
            if not Close_OK then
               Status := Close_Failed;
            elsif Read_Result = Intel_GPU_Firmware_Reader.Loaded then
               if Metadata_Matches then
                  Status := Loaded;
                  Address := To_Address (Integer_Address (Raw));
                  Bytes := File_Bytes; Plan := Candidate;
               else
                  Status := Metadata_Rejected;
               end if;
            end if;
         end if;
      end if;
      if Failed then Status := Transport_Failed; end if;
      if not Failed and then not Open_OK and then
        Open_Tag = (label => CuBit.Filesystems.REPLY_ACCESS_DENIED,
                    length => CuBit.Filesystems.Scalar_Reply_Words,
                    protocol => 0, ipc => <>, reserved => 0) and then
        Request.words (1 .. 3) = [0, 0, 0] and then
        (Request.words (0) = 0 or else Request.words (0) = Unsigned_64'Last)
      then Status := Access_Denied; end if;
      CuBit.Memory_Loans.Close (Loan);
   end Load;
end Intel_GPU_Firmware_File;
