pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.NineP_Codec; use CuBit.NineP_Codec;

procedure NineP_Tests is
   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   procedure Put_U16 (B : in out Byte_Array; Pos : Natural; V : Unsigned_16) is
   begin
      B (Pos)     := Unsigned_8 (V and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32 (B : in out Byte_Array; Pos : Natural; V : Unsigned_32) is
   begin
      B (Pos)     := Unsigned_8 (V and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      B (Pos + 2) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
      B (Pos + 3) := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64 (B : in out Byte_Array; Pos : Natural; V : Unsigned_64) is
   begin
      Put_U32 (B, Pos, Unsigned_32 (V and 16#FFFF_FFFF#));
      Put_U32 (B, Pos + 4, Unsigned_32 (Shift_Right (V, 32) and 16#FFFF_FFFF#));
   end Put_U64;

   Buf     : Byte_Array (0 .. 1023) := [others => 0];
   Written : Natural := 0;
   St      : Codec_Status;
   Errno   : POSIX_Errno;
begin
   --  1. Component validation (path traversal & control char defense).
   Check (Valid_Component ("track01.mp3"), "valid filename");
   Check (Valid_Component ("My Song (Live).flac"), "valid filename with spaces");
   Check (not Valid_Component (""), "reject empty component");
   Check (not Valid_Component ("."), "reject dot");
   Check (not Valid_Component (".."), "reject dotdot");
   Check (not Valid_Component ("a/b"), "reject slash");
   Check (not Valid_Component ("bad" & ASCII.NUL & "name"), "reject NUL");
   Check (not Valid_Component ("bad" & ASCII.LF), "reject newline");

   --  2. Tversion / Rversion round-trip.
   Encode_Tversion (Buf, 65_536, Written, St);
   Check (St = OK and then Written = 21, "Encode_Tversion length");
   declare
      Hdr   : Header;
      Msize : Unsigned_32;
   begin
      Decode_Header (Buf, Written, Hdr, St);
      Check (St = OK and then Hdr.Kind = Msg_Tversion and then Hdr.Tag = No_Tag, "Tversion header");
      Buf (4) := 101;   --  Rversion
      Decode_Rversion (Buf, Written, Msize, St);
      Check (St = OK and then Msize = 65_536, "Decode_Rversion valid");
      Buf (13) := Character'Pos ('X');
      Decode_Rversion (Buf, Written, Msize, St);
      Check (St = Protocol_Mismatch, "Decode_Rversion rejects bad version string");
   end;

   --  3. Tattach / Rattach & Rlerror.
   Encode_Tattach (Buf, 1, 0, "", Written, St);
   Check (St = OK and then Written = 23, "Encode_Tattach length");
   declare
      R : Byte_Array (0 .. 63) := [others => 0];
      Q : Qid;
   begin
      Put_U32 (R, 0, Header_Bytes + Qid_Bytes);
      R (4) := 105;   --  Rattach
      Put_U16 (R, 5, 1);
      R (7) := Qid_Dir;
      Put_U32 (R, 8, 7);
      Put_U64 (R, 12, 16#CAFE_BABE_1234_5678#);
      Decode_Rattach (R, 20, 1, Q, Errno, St);
      Check (St = OK and then Q.Kind = Qid_Dir and then Q.Version = 7
             and then Q.Path = 16#CAFE_BABE_1234_5678#, "Decode_Rattach");

      --  Rlerror with ENOENT (2)
      Put_U32 (R, 0, Header_Bytes + 4);
      R (4) := 7;
      Put_U16 (R, 5, 1);
      Put_U32 (R, 7, 2);
      Decode_Rattach (R, 11, 1, Q, Errno, St);
      Check (St = Remote_Error and then Errno = 2, "Rattach decodes Rlerror ENOENT");
   end;

   --  4. Twalk clone & step + Rwalk.
   Encode_Twalk_Clone (Buf, 2, 0, 1, Written, St);
   Check (St = OK and then Written = 17, "Encode_Twalk_Clone");
   Encode_Twalk_Step (Buf, 3, 1, 2, "..", Written, St);
   Check (St = Invalid_Name, "Encode_Twalk_Step rejects ..");
   Encode_Twalk_Step (Buf, 3, 1, 2, "album", Written, St);
   Check (St = OK and then Written = 24, "Encode_Twalk_Step valid");
   declare
      R : Byte_Array (0 .. 63) := [others => 0];
      Cnt : Natural;
      Q   : Qid;
   begin
      Put_U32 (R, 0, Header_Bytes + 2 + Qid_Bytes);
      R (4) := 111;
      Put_U16 (R, 5, 3);
      Put_U16 (R, 7, 1);
      R (9) := Qid_Dir;
      Put_U64 (R, 14, 99);
      Decode_Rwalk (R, 22, 3, Cnt, Q, Errno, St);
      Check (St = OK and then Cnt = 1 and then Q.Path = 99, "Decode_Rwalk");
   end;

   --  5. Tlopen / Rlopen, Tgetattr / Rgetattr, Tstatfs / Rstatfs.
   Encode_Tlopen (Buf, 4, 2, Dotl_Rdonly, Written, St);
   Check (St = OK and then Written = 15, "Encode_Tlopen");
   declare
      R   : Byte_Array (0 .. 255) := [others => 0];
      Q   : Qid;
      IOU : Unsigned_32;
      AI  : Attr_Info;
      SI  : Statfs_Info;
   begin
      Put_U32 (R, 0, Header_Bytes + Qid_Bytes + 4);
      R (4) := 13;
      Put_U16 (R, 5, 4);
      R (7) := Qid_File;
      Put_U64 (R, 12, 42);
      Put_U32 (R, 20, 65_536);
      Decode_Rlopen (R, 24, 4, Q, IOU, Errno, St);
      Check (St = OK and then Q.Path = 42 and then IOU = 65_536, "Decode_Rlopen");

      R := [others => 0];
      Put_U32 (R, 0, Header_Bytes + 153);
      R (4) := 25;
      Put_U16 (R, 5, 5);
      Put_U64 (R, 7, Unsigned_64 (Getattr_Basic));
      R (15) := Qid_File;
      Put_U64 (R, 20, 42);
      Put_U32 (R, 28, 8#100644#);
      Put_U64 (R, 56, 3_456_789);
      Decode_Rgetattr (R, 160, 5, AI, Errno, St);
      Check (St = OK and then AI.Size = 3_456_789 and then AI.Mode = 8#100644#, "Decode_Rgetattr");

      R := [others => 0];
      Put_U32 (R, 0, Header_Bytes + 60);
      R (4) := 9;
      Put_U16 (R, 5, 6);
      Put_U32 (R, 11, 4096);
      Put_U64 (R, 15, 1_000_000);
      Put_U64 (R, 23, 500_000);
      Decode_Rstatfs (R, 67, 6, SI, Errno, St);
      Check (St = OK and then SI.Block_Size = 4096 and then SI.Blocks = 1_000_000
             and then SI.Bfree = 500_000, "Decode_Rstatfs");
   end;

   --  6. Rreaddir & streaming Next_Dir_Entry.
   declare
      R     : Byte_Array (0 .. 127) := [others => 0];
      Start : Natural;
      Dlen  : Natural;
      Pos   : Natural;
      Has   : Boolean;
      Item  : Dir_Entry;
      Name1 : constant String := "song.mp3";
      Ent1  : constant Natural := 24 + Name1'Length;
   begin
      Put_U32 (R, 0, Unsigned_32 (Header_Bytes + 4 + Ent1));
      R (4) := 41;   --  Rreaddir
      Put_U16 (R, 5, 7);
      Put_U32 (R, 7, Unsigned_32 (Ent1));
      --  Entry at offset 11: qid(13) + next_offset(8) + d_type(1) + name_len(2) + name
      R (11) := Qid_File;
      Put_U64 (R, 16, 123);
      Put_U64 (R, 24, 1);
      R (32) := 8;   --  DT_REG
      Put_U16 (R, 33, Unsigned_16 (Name1'Length));
      for I in 0 .. Name1'Length - 1 loop
         R (35 + I) := Unsigned_8 (Character'Pos (Name1 (Name1'First + I)));
      end loop;
      Decode_Rreaddir (R, Header_Bytes + 4 + Ent1, 7, Start, Dlen, Errno, St);
      Check (St = OK and then Start = 11 and then Dlen = Ent1, "Decode_Rreaddir");
      Pos := Start;
      Next_Dir_Entry (R, Pos, Start + Dlen, Has, Item, St);
      Check (St = OK and then Has and then Item.Name_Len = Name1'Length
             and then Item.Name (1 .. Item.Name_Len) = Name1
             and then Item.Next_Offset = 1, "Next_Dir_Entry 1");
      Next_Dir_Entry (R, Pos, Start + Dlen, Has, Item, St);
      Check (St = OK and then not Has and then Pos = Start + Dlen, "Next_Dir_Entry EOF");
   end;

   --  7. Tread/Rread, Twrite/Rwrite, Tclunk/Rclunk.
   declare
      Payload : constant Byte_Array (0 .. 3) := [16#49#, 16#44#, 16#33#, 16#03#];
      Start, Dlen : Natural;
      WCount : Unsigned_32;
      R : Byte_Array (0 .. 31) := [others => 0];
   begin
      Encode_Tread (Buf, 8, 2, 1024, 4096, Written, St);
      Check (St = OK and then Written = 23, "Encode_Tread");

      Put_U32 (R, 0, Header_Bytes + 4 + 4);
      R (4) := 117;
      Put_U16 (R, 5, 8);
      Put_U32 (R, 7, 4);
      R (11 .. 14) := Payload;
      Decode_Rread (R, 15, 8, Start, Dlen, Errno, St);
      Check (St = OK and then Start = 11 and then Dlen = 4
             and then R (Start .. Start + Dlen - 1) = Payload, "Decode_Rread");

      Encode_Twrite (Buf, 9, 2, 0, Payload, Written, St);
      Check (St = OK and then Written = 27, "Encode_Twrite");
      Put_U32 (R, 0, Header_Bytes + 4);
      R (4) := 119;
      Put_U16 (R, 5, 9);
      Put_U32 (R, 7, 4);
      Decode_Rwrite (R, 11, 9, WCount, Errno, St);
      Check (St = OK and then WCount = 4, "Decode_Rwrite");

      Encode_Tclunk (Buf, 10, 2, Written, St);
      Check (St = OK and then Written = 11, "Encode_Tclunk");
      Put_U32 (R, 0, Header_Bytes);
      R (4) := 121;
      Put_U16 (R, 5, 10);
      Decode_Rclunk (R, 7, 10, Errno, St);
      Check (St = OK, "Decode_Rclunk");
   end;

   --  8. Adversarial fuzz: truncated, oversized length, bad opcodes, corrupted readdir.
   declare
      Seed : Unsigned_32 := 16#9E37_79B9#;
      Fuzz : Byte_Array (0 .. 255);
      Hdr  : Header;
      AI   : Attr_Info;
      SI   : Statfs_Info;
      Q    : Qid;
      Start, Dlen, Cnt : Natural;
      IOU, WCount : Unsigned_32;
   begin
      for Round in 1 .. 500 loop
         for I in Fuzz'Range loop
            Seed := Seed xor Shift_Left (Seed, 13);
            Seed := Seed xor Shift_Right (Seed, 17);
            Seed := Seed xor Shift_Left (Seed, 5);
            Fuzz (I) := Unsigned_8 (Seed and 16#FF#);
         end loop;
         declare
            L : constant Natural := Natural (Seed mod 256);
         begin
            Decode_Header (Fuzz, L, Hdr, St);
            Decode_Rattach (Fuzz, L, 1, Q, Errno, St);
            Decode_Rwalk (Fuzz, L, 1, Cnt, Q, Errno, St);
            Decode_Rlopen (Fuzz, L, 1, Q, IOU, Errno, St);
            Decode_Rgetattr (Fuzz, L, 1, AI, Errno, St);
            Decode_Rstatfs (Fuzz, L, 1, SI, Errno, St);
            Decode_Rread (Fuzz, L, 1, Start, Dlen, Errno, St);
            Decode_Rreaddir (Fuzz, L, 1, Start, Dlen, Errno, St);
            Decode_Rwrite (Fuzz, L, 1, WCount, Errno, St);
            Decode_Rclunk (Fuzz, L, 1, Errno, St);
         end;
      end loop;
      Check (True, "500 adversarial fuzz rounds completed without exception");
   end;

   Ada.Text_IO.Put_Line
     ("NineP tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end NineP_Tests;
