-------------------------------------------------------------------------------
--  CuBit models.svc — Read-Only GGUF Loader into Sealed CuBit Memory Objects
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Filesystems;
with CuBit.Log;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Owned_Reservations;
with CuBit.Volume_Descriptions;
with Memory_Object_ABI;
with Models.Broker;
with Startup;

package body GGUF_Loader is
   package FS   renames CuBit.Filesystem_Sessions;
   package FQ   renames CuBit.Filesystem_Queues;
   package MABI renames Memory_Object_ABI;
   package ORsv renames CuBit.Owned_Reservations;
   package VD   renames CuBit.Volume_Descriptions;
   use type FS.Token;
   use type FS.Wait_Result;
   use type MABI.Outcome;
   use type Models.Byte_Offset;
   use type Models.GGUF.Parse_Status;

   ARENA_PAGES : constant := 256;
   PATH_AT     : constant := 0;
   DATA_AT     : constant := FQ.Page_Bytes;
   CHUNK_BYTES : constant := (ARENA_PAGES - 1) * FQ.Page_Bytes;

   DEFAULT_ROOT : constant String := "@system/models/";

   procedure Free_Parsed is new Ada.Unchecked_Deallocation
     (Models.GGUF.Parsed_GGUF, Parsed_GGUF_Access);

   function Call
     (Sess     : in out FS.Session;
      Item     : FQ.Request;
      Deadline : Unsigned_64;
      Value    : out Unsigned_64) return Unsigned_32
   is
      Tag    : FS.Token;
      Answer : FQ.Queues.Completion;
      Got    : Boolean;
      Waited : FS.Wait_Result;
   begin
      Value := 0;
      if not FS.Can_Submit (Sess) then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      FS.Submit (Sess, Item, Tag);
      if Tag = 0 then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      FS.Wait_Answer (Sess, Deadline, Waited);
      if Waited /= FS.Answer_Waiting then
         return CuBit.Messages.REPLY_TIMEOUT;
      end if;
      FS.Reap (Sess, Answer, Got);
      if not Got or else Answer.Tag /= Tag then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      Value := Answer.Answer.Value;
      return Answer.Answer.Status;
   end Call;

   function Is_Safe_Path (S : String) return Boolean is
   begin
      if S'Length = 0 or else S'Length > 200 then
         return False;
      end if;
      for C of S loop
         if C not in '!' .. '~' then
            return False;
         end if;
      end loop;
      for I in S'First .. S'Last - 1 loop
         if S (I .. I + 1) = ".." then
            return False;
         end if;
      end loop;
      return True;
   end Is_Safe_Path;

   function Full_Path_For (Name : String) return String is
   begin
      if Name'Length >= DEFAULT_ROOT'Length
        and then Name (Name'First .. Name'First + DEFAULT_ROOT'Length - 1) = DEFAULT_ROOT
      then
         return Name;
      else
         return DEFAULT_ROOT & Name;
      end if;
   end Full_Path_For;

   procedure Release (Item : in out Loaded_GGUF) is
      Ignore_O : MABI.Outcome;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_O, Ignore_B);
   begin
      if Item.Parsed /= null then
         Free_Parsed (Item.Parsed);
      end if;
      if Item.Use_Owned_Region then
         if Item.RO_Address /= System.Null_Address and then Item.Owned_Bytes > 0 then
            Ignore_B := ORsv.Free
              (Unsigned_64 (To_Integer (Item.RO_Address)), Item.Owned_Bytes);
         end if;
      elsif MO.Valid (Item.Mem_Obj) then
         if Item.RO_Address /= System.Null_Address then
            Ignore_O := MO.Unmap (Item.Mem_Obj);
         end if;
         Ignore_B := MO.Close (Item.Mem_Obj);
      end if;
      Item.Mem_Obj          := MO.No_Memory;
      Item.Use_Owned_Region := False;
      Item.Owned_Bytes      := 0;
      Item.RO_Address       := System.Null_Address;
      Item.Byte_Len         := 0;
      Item.Digest           := Models.Zero_Digest;
      Item.Elapsed_Ms       := 0;
   end Release;

   procedure Load_From_FS
     (Name                : String;
      Per_Chunk_Budget_Ms : Natural := 0;
      Item                : in out Loaded_GGUF;
      Status              : out Load_Status)
   is
      function Op_Deadline return Unsigned_64 is
        (if Per_Chunk_Budget_Ms = 0
         then CuBit.Messages.Wait_Forever
         else CuBit.Messages.Deadline_After (Unsigned_64 (Per_Chunk_Budget_Ms)));

      Started       : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Sess          : FS.Session;
      Queue_Opened  : Boolean := False;
      Handle        : Unsigned_64 := 0;
      Ignore_U      : Unsigned_64 := 0;
      Ignore_St     : Unsigned_32;
      pragma Unreferenced (Ignore_St);
      Inspect_St    : Unsigned_32;
      File_Bytes    : Unsigned_64 := 0;
      Pages_Need    : Unsigned_64 := 0;
      Use_Owned     : Boolean := False;
      Owned_Base_U  : Unsigned_64 := 0;
      Owned_Span    : Unsigned_64 := 0;
      RW_Addr       : System.Address := System.Null_Address;
      MO_Obj        : MO.Memory := MO.No_Memory;
      MO_Res        : MABI.Outcome;
      Ignore_B      : Boolean;
      pragma Unreferenced (Ignore_B);
      At_Byte       : Models.Byte_Offset := 0;
      Next_Log_Byte : Models.Byte_Offset := 256 * 1024 * 1024;
      Count         : Unsigned_64 := 0;
      Read_St       : Unsigned_32;
      Parse_Res     : Models.GGUF.Parse_Status;

      procedure Cleanup_Backing is
      begin
         if Use_Owned then
            if Owned_Base_U /= 0 and then Owned_Span > 0 then
               Ignore_B := ORsv.Free (Owned_Base_U, Owned_Span);
               Owned_Base_U := 0;
               Owned_Span   := 0;
            end if;
         elsif MO.Valid (MO_Obj) then
            if RW_Addr /= System.Null_Address then
               MO_Res := MO.Unmap (MO_Obj);
               RW_Addr := System.Null_Address;
            end if;
            Ignore_B := MO.Close (MO_Obj);
            MO_Obj := MO.No_Memory;
         end if;
      end Cleanup_Backing;
   begin
      Status := Err_Invalid_Path;
      if not Is_Safe_Path (Name) then
         return;
      end if;

      declare
         Path : constant String := Full_Path_For (Name);
      begin
         if not Is_Safe_Path (Path) then
            return;
         end if;

         Release (Item);

         FS.Open (Sess, Startup.Filesystem, ARENA_PAGES, Queue_Opened);
         if not Queue_Opened then
            Status := Err_No_Filesystem;
            return;
         end if;

         declare
            Path_Buf : String (1 .. Path'Length)
              with Import, Address => FS.Arena (Sess) + Storage_Offset (PATH_AT);
         begin
            Path_Buf := Path;
            if Call (Sess,
                     (Operation => FQ.Queue_Open,
                      Options => Unsigned_32 (CuBit.Filesystems.OPEN_READ_ONLY),
                      Length => Unsigned_64 (Path'Length),
                      Arena_Offset => PATH_AT, others => <>),
                     Op_Deadline, Handle) /= CuBit.Filesystems.REPLY_OK
            then
               FS.Close (Sess);
               Status := Err_Open_Failed;
               return;
            end if;
         end;

         --  1. Query exact byte size via Queue_Describe (Directory.Inspection.V1).
         Inspect_St := Call
           (Sess,
            (Operation => FQ.Queue_Describe, Handle => Handle,
             Length => CuBit.Filesystems.DIRECTORY_INSPECTION_BYTES,
             Arena_Offset => DATA_AT, others => <>),
            Op_Deadline, Ignore_U);
         if Inspect_St /= CuBit.Filesystems.REPLY_OK then
            Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                               Op_Deadline, Ignore_U);
            FS.Close (Sess);
            Status := Err_Describe_Failed;
            return;
         end if;

         declare
            Info : CuBit.Filesystems.Entry_Inspection
              with Import, Address => FS.Arena (Sess) + Storage_Offset (DATA_AT);
         begin
            File_Bytes := Info.sizeBytes;
         end;

         if File_Bytes < 24
           or else File_Bytes > Unsigned_64 (Models.GGUF.Max_Buffer_Bytes)
         then
            Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                               Op_Deadline, Ignore_U);
            FS.Close (Sess);
            Status := Err_File_Too_Large;
            return;
         end if;

         --  2. Allocate backing storage (Memory_Object for <= 1 GiB, or
         --     CuBit.Owned_Reservations for > 1 GiB models with no 1 GiB cap).
         Pages_Need := (File_Bytes + 4095) / 4096;
         Use_Owned  := Pages_Need > Unsigned_64 (MABI.Maximum_Pages);

         if Use_Owned then
            Owned_Span   := ORsv.Page_Round (File_Bytes);
            Owned_Base_U := ORsv.Allocate (Owned_Span);
            if Owned_Base_U = 0 then
               Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                                  Op_Deadline, Ignore_U);
               FS.Close (Sess);
               Status := Err_Memory_Object;
               return;
            end if;
            RW_Addr := To_Address (Integer_Address (Owned_Base_U));
         else
            MO_Res := MO.Create
              (Self => MO.Own_Process,
               Pages => MABI.Page_Count (Pages_Need),
               Writable => True,
               Item => MO_Obj,
               Grant => False);
            if MO_Res /= MABI.Done then
               Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                                  Op_Deadline, Ignore_U);
               FS.Close (Sess);
               Status := Err_Memory_Object;
               return;
            end if;

            MO_Res := MO.Map (MO_Obj, Writable => True, Address => RW_Addr);
            if MO_Res /= MABI.Done or else RW_Addr = System.Null_Address then
               Cleanup_Backing;
               Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                                  Op_Deadline, Ignore_U);
               FS.Close (Sess);
               Status := Err_Memory_Object;
               return;
            end if;
         end if;

         --  3. Stream 1 MiB chunks directly from filesystem arena into backing storage.
         declare
            File_Off : constant Models.Byte_Offset := Models.Byte_Offset (File_Bytes);
            Dst      : Models.Byte_Array (0 .. File_Off - 1)
              with Import, Address => RW_Addr;
         begin
            while At_Byte < File_Off loop
               Read_St := Call
                 (Sess,
                  (Operation => FQ.Queue_Read_At, Handle => Handle,
                   Position => Unsigned_64 (At_Byte), Length => CHUNK_BYTES,
                   Arena_Offset => DATA_AT, others => <>),
                  Op_Deadline, Count);
               if Read_St /= CuBit.Filesystems.REPLY_OK or else Count > CHUNK_BYTES then
                  Cleanup_Backing;
                  Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                                     Op_Deadline, Ignore_U);
                  FS.Close (Sess);
                  Status := Err_Read_Failed;
                  return;
               end if;
               exit when Count = 0;
               declare
                  Take : constant Models.Byte_Offset :=
                    Models.Byte_Offset'Min (Models.Byte_Offset (Count), File_Off - At_Byte);
                  Src  : Models.Byte_Array (0 .. Take - 1)
                    with Import, Address => FS.Arena (Sess) + Storage_Offset (DATA_AT);
               begin
                  Dst (At_Byte .. At_Byte + Take - 1) := Src;
                  At_Byte := At_Byte + Take;
                  if At_Byte >= Next_Log_Byte and then At_Byte < File_Off then
                     CuBit.Log.Info
                       ("models: reading '" & Name & "'" &
                        Models.Byte_Offset'Image (At_Byte / (1024 * 1024)) & " /" &
                        Models.Byte_Offset'Image (File_Off / (1024 * 1024)) & " MiB");
                     Next_Log_Byte := Next_Log_Byte + 256 * 1024 * 1024;
                  end if;
               end;
            end loop;
         end;

         Ignore_St := Call (Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                            Op_Deadline, Ignore_U);
         FS.Close (Sess);

         if At_Byte /= Models.Byte_Offset (File_Bytes) then
            Cleanup_Backing;
            Status := Err_Read_Failed;
            return;
         end if;

         --  4. Seal backing pages READ-ONLY in hardware page tables!
         if Use_Owned then
            if not ORsv.Change (Owned_Base_U, Owned_Span, ORsv.Make_Read_Only) then
               Cleanup_Backing;
               Status := Err_Seal_RO_Failed;
               return;
            end if;
            Item.Use_Owned_Region := True;
            Item.Owned_Bytes      := Owned_Span;
            Item.RO_Address       := RW_Addr;
            Item.Mem_Obj          := MO.No_Memory;
         else
            MO_Res := MO.Unmap (MO_Obj);
            if MO_Res /= MABI.Done then
               Ignore_B := MO.Close (MO_Obj);
               Status := Err_Seal_RO_Failed;
               return;
            end if;
            RW_Addr := System.Null_Address;

            MO_Res := MO.Map (MO_Obj, Writable => False, Address => Item.RO_Address);
            if MO_Res /= MABI.Done or else Item.RO_Address = System.Null_Address then
               Ignore_B := MO.Close (MO_Obj);
               Status := Err_Seal_RO_Failed;
               return;
            end if;
            Item.Use_Owned_Region := False;
            Item.Owned_Bytes      := 0;
            Item.Mem_Obj          := MO_Obj;
         end if;

         Item.Byte_Len := Models.Byte_Offset (File_Bytes);

         --  5. FIPS 140-3 approved SHA-256 + SPARK-proved Models.GGUF.Parse
         --     directly over the hardware read-only sealed pages!
         Item.Parsed := new Models.GGUF.Parsed_GGUF;
         declare
            RO_Data : Models.Byte_Array (0 .. Item.Byte_Len - 1)
              with Import, Address => Item.RO_Address;
         begin
            Item.Digest := Models.Broker.Compute_SHA256 (RO_Data);
            Models.GGUF.Parse (RO_Data, Item.Parsed.all, Parse_Res);
         end;

         if Parse_Res /= Models.GGUF.Parse_Ok or else not Item.Parsed.Valid then
            Release (Item);
            Status := Err_Invalid_GGUF;
            return;
         end if;

         Item.Elapsed_Ms := CuBit.Monotonic.Milliseconds - Started;
         Status := Load_Ok;
      end;
   end Load_From_FS;

   procedure Probe_Catalog_Downloaded
     (Downloaded : out Models.Catalog.Downloaded_Map;
      Budget_Ms  : Natural := 3_000)
   is
      Deadline     : constant Unsigned_64 :=
        CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Probe_Sess   : FS.Session;
      Queue_Opened : Boolean := False;
      Handle       : Unsigned_64 := 0;
      Ignore_U     : Unsigned_64 := 0;
      Ignore_St    : Unsigned_32;
      pragma Unreferenced (Ignore_St);
   begin
      for I in Models.Catalog.Entry_Index loop
         Downloaded (I) := Models.Catalog.Entry_Is_Builtin (I);
      end loop;

      FS.Open (Probe_Sess, Startup.Filesystem, 2, Queue_Opened);
      if not Queue_Opened then
         return;
      end if;

      for I in Models.Catalog.Entry_Index loop
         if Models.Catalog.Entry_Is_GGUF (I) then
            declare
               Path : constant String := Full_Path_For (Models.Catalog.Entry_Id (I));
            begin
               if Is_Safe_Path (Path) and then Path'Length <= FQ.Page_Bytes then
                  declare
                     Path_Buf : String (1 .. Path'Length)
                       with Import, Address => FS.Arena (Probe_Sess) + Storage_Offset (PATH_AT);
                  begin
                     Path_Buf := Path;
                     if Call (Probe_Sess,
                              (Operation => FQ.Queue_Open,
                               Options => Unsigned_32 (CuBit.Filesystems.OPEN_READ_ONLY),
                               Length => Unsigned_64 (Path'Length),
                               Arena_Offset => PATH_AT, others => <>),
                              Deadline, Handle) = CuBit.Filesystems.REPLY_OK
                     then
                        Downloaded (I) := True;
                        Ignore_St := Call
                          (Probe_Sess,
                           (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                           Deadline, Ignore_U);
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      FS.Close (Probe_Sess);
   end Probe_Catalog_Downloaded;

   procedure Probe_Storage_And_Fetch
     (Snap      : out Fetch_Status_Snapshot;
      Budget_Ms : Natural := 800)
   is
      Deadline     : constant Unsigned_64 :=
        CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Probe_Sess   : FS.Session;
      Queue_Opened : Boolean := False;
      Handle       : Unsigned_64 := 0;
      Count        : Unsigned_64 := 0;
      Val          : Unsigned_64 := 0;
      Ignore_U     : Unsigned_64 := 0;
      Ignore_St    : Unsigned_32;
      pragma Unreferenced (Ignore_St);

      procedure Put_Str (Dst : out String; Len : out Natural; S : String) is
         N : constant Natural := Natural'Min (Dst'Length, S'Length);
      begin
         Dst := [others => ' '];
         if N > 0 then
            Dst (Dst'First .. Dst'First + N - 1) := S (S'First .. S'First + N - 1);
         end if;
         Len := N;
      end Put_Str;

      function Parse_Nat (S : String) return Natural is
         Acc : Unsigned_64 := 0;
      begin
         for C of S loop
            exit when C not in '0' .. '9';
            Acc := Acc * 10 + Unsigned_64 (Character'Pos (C) - Character'Pos ('0'));
            exit when Acc > Unsigned_64 (Natural'Last);
         end loop;
         return Natural (Unsigned_64'Min (Acc, Unsigned_64 (Natural'Last)));
      end Parse_Nat;

      procedure Parse_Progress_Line (Line : String) is
         P     : Positive := Line'First;
         Field : Natural := 0;
         Start : Positive := Line'First;
      begin
         while P <= Line'Last loop
            if Line (P) = '|' or else Line (P) = ASCII.LF or else Line (P) = ASCII.CR or else P = Line'Last then
               declare
                  Stop : constant Natural :=
                    (if Line (P) = '|' or else Line (P) = ASCII.LF or else Line (P) = ASCII.CR
                     then P - 1 else P);
                  Seg  : constant String :=
                    (if Stop >= Start then Line (Start .. Stop) else "");
               begin
                  Field := Field + 1;
                  case Field is
                     when 1 => Put_Str (Snap.Stage, Snap.Stage_Len, Seg);
                     when 2 => Put_Str (Snap.Model_Id, Snap.Model_Len, Seg);
                     when 3 => Snap.Pct := Natural'Min (100, Parse_Nat (Seg));
                     when 4 => Snap.Done_MiB := Parse_Nat (Seg);
                     when 5 => Snap.Total_MiB := Parse_Nat (Seg);
                     when 6 => Put_Str (Snap.Detail, Snap.Detail_Len, Seg);
                     when others => null;
                  end case;
               end;
               exit when Line (P) = ASCII.LF or else Line (P) = ASCII.CR;
               Start := P + 1;
            end if;
            P := P + 1;
         end loop;
      end Parse_Progress_Line;
   begin
      Snap := (others => <>);
      FS.Open (Probe_Sess, Startup.Filesystem, 2, Queue_Opened);
      if not Queue_Opened then
         return;
      end if;

      --  1. Query @system/models/ volume free space via Volume.Description.V1.
      declare
         Root_Buf : String (1 .. DEFAULT_ROOT'Length)
           with Import, Address => FS.Arena (Probe_Sess) + Storage_Offset (PATH_AT);
         Raw_Rec  : VD.Record_Image
           with Import, Address => FS.Arena (Probe_Sess) + Storage_Offset (PATH_AT);
         Copy_Rec : VD.Record_Image;
         Desc     : VD.Description;
         Dec_Ok   : Boolean := False;
      begin
         Root_Buf := DEFAULT_ROOT;
         if Call (Probe_Sess,
                  (Operation    => FQ.Queue_Describe_Volume,
                   Position     => Unsigned_64 (DEFAULT_ROOT'Length),
                   Length       => FQ.Volume_Description_Bytes,
                   Arena_Offset => PATH_AT, others => <>),
                  Deadline, Val) = CuBit.Filesystems.REPLY_OK
           and then Val >= VD.Record_Bytes
         then
            Copy_Rec := Raw_Rec;
            VD.Decode (Copy_Rec, Desc, Dec_Ok);
            if Dec_Ok then
               declare
                  Avail_B : constant Unsigned_64 := Desc.Free_Blocks + Desc.Releasing_Blocks;
                  Blk     : constant Unsigned_64 := Unsigned_64 (Desc.Block);
                  Bytes   : constant Unsigned_64 :=
                    (if Blk > 0 and then Avail_B <= Unsigned_64'Last / Blk
                     then Avail_B * Blk else Unsigned_64'Last);
               begin
                  Snap.Free_Disk_MiB :=
                    Natural (Unsigned_64'Min (Bytes / (1024 * 1024), Unsigned_64 (Natural'Last)));
                  Snap.Free_Valid := True;
               end;
            end if;
         end if;
      end;

      --  2. Read optional @system/models/.fetch-progress (single line <= 256 B).
      declare
         Prog_Path : constant String := DEFAULT_ROOT & ".fetch-progress";
         Path_Buf  : String (1 .. Prog_Path'Length)
           with Import, Address => FS.Arena (Probe_Sess) + Storage_Offset (PATH_AT);
      begin
         Path_Buf := Prog_Path;
         if Call (Probe_Sess,
                  (Operation    => FQ.Queue_Open,
                   Options      => Unsigned_32 (CuBit.Filesystems.OPEN_READ_ONLY),
                   Length       => Unsigned_64 (Prog_Path'Length),
                   Arena_Offset => PATH_AT, others => <>),
                  Deadline, Handle) = CuBit.Filesystems.REPLY_OK
           and then Handle /= 0
         then
            if Call (Probe_Sess,
                     (Operation    => FQ.Queue_Read_At,
                      Handle       => Handle,
                      Position     => 0,
                      Length       => 256,
                      Arena_Offset => DATA_AT, others => <>),
                     Deadline, Count) = CuBit.Filesystems.REPLY_OK
              and then Count > 0
            then
               declare
                  N : constant Natural := Natural (Unsigned_64'Min (Count, 256));
                  Data_Buf : String (1 .. N)
                    with Import, Address => FS.Arena (Probe_Sess) + Storage_Offset (DATA_AT);
               begin
                  Parse_Progress_Line (Data_Buf);
               end;
            end if;
            Ignore_St := Call
              (Probe_Sess, (Operation => FQ.Queue_Close, Handle => Handle, others => <>),
               Deadline, Ignore_U);
         end if;
      end;

      FS.Close (Probe_Sess);
   end Probe_Storage_And_Fetch;

   function Digest_Prefix_Hex (D : Models.Digest_256) return String is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      Out_S : String (1 .. 16);
   begin
      for I in 0 .. 7 loop
         declare
            B : constant Models.Byte := D (I);
         begin
            Out_S (I * 2 + 1) := Hex (Integer (Shift_Right (B, 4)) + 1);
            Out_S (I * 2 + 2) := Hex (Integer (B and 16#0F#) + 1);
         end;
      end loop;
      return Out_S;
   end Digest_Prefix_Hex;

end GGUF_Loader;
