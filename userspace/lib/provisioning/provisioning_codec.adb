------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved CCL wire codec for (node-hello v1 ...) and
--  (machine-claim v1 ...) messages plus SAS pairing code formatting.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Scanner; use CCL.Scanner;

package body Provisioning_Codec with SPARK_Mode is

   use type Disk_Policy.Disk_Bus;
   use type Disk_Policy.Disk_State;

   function Bus_Image (B : Disk_Policy.Disk_Bus) return String is
     (case B is
         when Disk_Policy.Bus_NVMe    => "nvme",
         when Disk_Policy.Bus_UFS     => "ufs",
         when Disk_Policy.Bus_VirtIO  => "virtio",
         when Disk_Policy.Bus_SATA    => "sata",
         when Disk_Policy.Bus_USB     => "usb",
         when Disk_Policy.Bus_Unknown => "unknown");

   function State_Image (S : Disk_Policy.Disk_State) return String is
     (case S is
         when Disk_Policy.State_Blank                 => "blank",
         when Disk_Policy.State_CuBit_Reprovisionable => "cubit",
         when Disk_Policy.State_Other_Data            => "other");

   function Codec_Status_Image (S : Codec_Status) return String is
     (case S is
         when Codec_Valid            => "valid",
         when Codec_Empty            => "empty",
         when Codec_Bad_Header       => "bad-header",
         when Codec_Syntax_Error     => "syntax-error",
         when Codec_Unknown_Key      => "unknown-key",
         when Codec_Bad_Value        => "bad-value",
         when Codec_Too_Many_Disks   => "too-many-disks",
         when Codec_Buffer_Too_Small => "buffer-too-small");

   --  Standard Crockford Base32 alphabet (32 distinct symbols; excludes I/L/O/U)
   SAS_Alphabet : constant String (1 .. 32) := "0123456789ABCDEFGHJKMNPQRSTVWXYZ";

   function Format_SAS (D : Digest_32) return SAS_Code is
      Out_S : SAS_Code := "----" & "-" & "----";
   begin
      Out_S (1) := SAS_Alphabet (Natural (D (0) and 31) + 1);
      Out_S (2) := SAS_Alphabet (Natural (D (1) and 31) + 1);
      Out_S (3) := SAS_Alphabet (Natural (D (2) and 31) + 1);
      Out_S (4) := SAS_Alphabet (Natural (D (3) and 31) + 1);
      Out_S (5) := '-';
      Out_S (6) := SAS_Alphabet (Natural (D (4) and 31) + 1);
      Out_S (7) := SAS_Alphabet (Natural (D (5) and 31) + 1);
      Out_S (8) := SAS_Alphabet (Natural (D (6) and 31) + 1);
      Out_S (9) := SAS_Alphabet (Natural (D (7) and 31) + 1);
      return Out_S;
   end Format_SAS;

   ---------------------------------------------------------------------------
   --  Bounded string/hex readers (basic tokenizing delegated to CCL.Scanner)
   ---------------------------------------------------------------------------

   procedure Read_Quoted
     (Source : String;
      Pos    : in out Positive;
      Text   : out Disk_Policy.Bounded_Text;
      OK     : out Boolean)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Message_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if OK then Pos > Pos'Old)
   is
      Start_Pos : constant Positive := Pos;
      Len       : Natural range 0 .. Disk_Policy.Max_Text_Length := 0;
   begin
      Text := (others => <>);
      Expect_Char (Source, Pos, '"', OK);
      if not OK then
         return;
      end if;
      OK := False;

      while Pos <= Source'Last loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos > Start_Pos and then Pos <= Source'Last);
         if Source (Pos) = '"' then
            Pos := Pos + 1;
            Text.Length := Len;
            OK := True;
            return;
         elsif Character'Pos (Source (Pos)) < 32 or else Character'Pos (Source (Pos)) > 126 then
            return;
         elsif Len = Disk_Policy.Max_Text_Length then
            return;
         else
            Len := Len + 1;
            Text.Data (Len) := Source (Pos);
            Pos := Pos + 1;
         end if;
      end loop;
   end Read_Quoted;

   procedure Read_Hex_64
     (Source : String;
      Pos    : in out Positive;
      Hex    : out Node_Enrollment.Hex_64;
      OK     : out Boolean)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Message_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if OK then Pos > Pos'Old and then Node_Enrollment.Is_Hex_64 (Hex))
   is
      T : Disk_Policy.Bounded_Text;
   begin
      Hex := Node_Enrollment.Zero_Hex_64;
      Read_Quoted (Source, Pos, T, OK);
      if not OK or else T.Length /= 64 then
         OK := False;
         return;
      end if;
      if not Node_Enrollment.Is_Hex_64 (T.Data) then
         OK := False;
         return;
      end if;
      Hex := T.Data;
   end Read_Hex_64;

   procedure Parse_Disk_Record
     (Source : String;
      Pos    : in out Positive;
      Disk   : out Disk_Policy.Inventory_Disk;
      Status : out Codec_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Message_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if Status = Codec_Valid then Pos > Pos'Old)
   is
      Start_Pos      : constant Positive := Pos;
      First, V_First : Positive;
      Last, V_Last   : Natural;
      OK             : Boolean;
      Val_U64        : Unsigned_64;
      Val_Bool       : Boolean;
      Val_Text       : Disk_Policy.Bounded_Text;
   begin
      Disk := (others => <>);
      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos >= Start_Pos and then Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Codec_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            Status := Codec_Valid;
            return;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "number") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 > Unsigned_64 (Unsigned_32'Last) then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Number := Unsigned_32 (Val_U64);
         elsif Span_Equals (Source, First, Last, "bus") then
            Read_Atom (Source, Pos, V_First, V_Last, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            if Span_Equals (Source, V_First, V_Last, "nvme") then
               Disk.Bus := Disk_Policy.Bus_NVMe;
            elsif Span_Equals (Source, V_First, V_Last, "ufs") then
               Disk.Bus := Disk_Policy.Bus_UFS;
            elsif Span_Equals (Source, V_First, V_Last, "virtio") then
               Disk.Bus := Disk_Policy.Bus_VirtIO;
            elsif Span_Equals (Source, V_First, V_Last, "sata") then
               Disk.Bus := Disk_Policy.Bus_SATA;
            elsif Span_Equals (Source, V_First, V_Last, "usb") then
               Disk.Bus := Disk_Policy.Bus_USB;
            else
               Disk.Bus := Disk_Policy.Bus_Unknown;
            end if;
         elsif Span_Equals (Source, First, Last, "state") then
            Read_Atom (Source, Pos, V_First, V_Last, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            if Span_Equals (Source, V_First, V_Last, "blank") then
               Disk.State := Disk_Policy.State_Blank;
            elsif Span_Equals (Source, V_First, V_Last, "cubit") then
               Disk.State := Disk_Policy.State_CuBit_Reprovisionable;
            elsif Span_Equals (Source, V_First, V_Last, "other") then
               Disk.State := Disk_Policy.State_Other_Data;
            else
               Status := Codec_Bad_Value;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "removable") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Removable := Val_Bool;
         elsif Span_Equals (Source, First, Last, "block-bytes") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else (Val_U64 /= 512 and then Val_U64 /= 4096) then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Block_Bytes := Disk_Policy.Block_Size_Bytes (Val_U64);
         elsif Span_Equals (Source, First, Last, "blocks") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Blocks := Val_U64;
         elsif Span_Equals (Source, First, Last, "model") then
            Read_Quoted (Source, Pos, Val_Text, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Model := Val_Text;
         elsif Span_Equals (Source, First, Last, "serial") then
            Read_Quoted (Source, Pos, Val_Text, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Disk.Serial := Val_Text;
         else
            Status := Codec_Unknown_Key;
            return;
         end if;

         Expect_Char (Source, Pos, ')', OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;
      end loop;
   end Parse_Disk_Record;

   procedure Parse_Node_Hello
     (Source : String;
      Hello  : out Node_Hello;
      Status : out Codec_Status)
   is
      Pos      : Positive := 1;
      First    : Positive;
      Last     : Natural;
      OK       : Boolean;
      Val_Hex  : Node_Enrollment.Hex_64;
      Val_Bool : Boolean;
      Disk     : Disk_Policy.Inventory_Disk;
      Sub_St   : Codec_Status;
   begin
      Hello := (others => <>);

      if Source'Length = 0 then
         Status := Codec_Empty;
         return;
      end if;

      Skip_Whitespace (Source, Pos);
      if Pos > Source'Last then
         Status := Codec_Empty;
         return;
      end if;

      Expect_Char (Source, Pos, '(', OK);
      if not OK then
         Status := Codec_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "node-hello") then
         Status := Codec_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "v1") then
         Status := Codec_Bad_Header;
         return;
      end if;

      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Codec_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            exit;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "hardware-id") then
            Read_Hex_64 (Source, Pos, Val_Hex, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Hello.Identity.Hardware_ID := Val_Hex;
         elsif Span_Equals (Source, First, Last, "tpm2-ek") then
            Read_Hex_64 (Source, Pos, Val_Hex, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Hello.Identity.Has_TPM2_EK    := True;
            Hello.Identity.TPM2_EK_SHA256 := Val_Hex;
         elsif Span_Equals (Source, First, Last, "tpm2-quote") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Hello.Identity.TPM2_Quote_Verified := Val_Bool;
         elsif Span_Equals (Source, First, Last, "secure-boot") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Hello.Identity.Secure_Boot_Enabled := Val_Bool;
         elsif Span_Equals (Source, First, Last, "disk") then
            Parse_Disk_Record (Source, Pos, Disk, Sub_St);
            if Sub_St /= Codec_Valid then
               Status := Sub_St;
               return;
            end if;
            if Hello.Inventory.Count = Disk_Policy.Max_Disks then
               Status := Codec_Too_Many_Disks;
               return;
            end if;
            Hello.Inventory.Count := Hello.Inventory.Count + 1;
            Hello.Inventory.Disks (Hello.Inventory.Count) := Disk;
         else
            Status := Codec_Unknown_Key;
            return;
         end if;
      end loop;

      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Last then
         Status := Codec_Syntax_Error;
         return;
      end if;

      if not Node_Enrollment.Is_Hex_64 (Hello.Identity.Hardware_ID)
        or else Hello.Identity.Hardware_ID = Node_Enrollment.Zero_Hex_64
      then
         Status := Codec_Bad_Value;
         return;
      end if;

      Status := Codec_Valid;
   end Parse_Node_Hello;

   ---------------------------------------------------------------------------
   --  Format & Parse (machine-claim v1 ...)
   ---------------------------------------------------------------------------

   procedure Append_Str
     (Buf : in out String;
      Len : in out Natural;
      S   : String;
      OK  : in out Boolean)
   with Pre  => Buf'First = 1 and then Buf'Length <= Max_Message_Bytes
                and then Len <= Buf'Length,
        Post => Len <= Buf'Length
   is
   begin
      if not OK then
         return;
      end if;
      if S'Length > Buf'Length - Len then
         OK := False;
         return;
      end if;
      for I in 0 .. S'Length - 1 loop
         pragma Loop_Invariant (Len + I <= Buf'Length);
         Buf (Len + 1 + I) := S (S'First + I);
      end loop;
      Len := Len + S'Length;
   end Append_Str;

   procedure Append_U64
     (Buf : in out String;
      Len : in out Natural;
      Val : Unsigned_64;
      OK  : in out Boolean)
   with Pre  => Buf'First = 1 and then Buf'Length <= Max_Message_Bytes
                and then Len <= Buf'Length,
        Post => Len <= Buf'Length
   is
      Digits_Buf : String (1 .. 20) := [others => '0'];
      Pos        : Natural range 0 .. 20 := 20;
      V          : Unsigned_64 := Val;
   begin
      if V = 0 then
         Append_Str (Buf, Len, "0", OK);
         return;
      end if;
      while V > 0 and then Pos > 0 loop
         pragma Loop_Variant (Decreases => V);
         pragma Loop_Invariant (Pos in 1 .. 20);
         Digits_Buf (Pos) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
         V := V / 10;
         Pos := Pos - 1;
      end loop;
      Append_Str (Buf, Len, Digits_Buf (Pos + 1 .. 20), OK);
   end Append_U64;

   procedure Format_Machine_Claim
     (Claim  : Node_Enrollment.Machine_Claim;
      Buffer : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
   begin
      Buffer := [others => ' '];
      Length := 0;
      OK     := True;

      Append_Str (Buffer, Length, "(machine-claim v1" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (hardware-id """, OK);
      Append_Str (Buffer, Length, Claim.Hardware_ID, OK);
      Append_Str (Buffer, Length, """)" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (epoch ", OK);
      Append_U64 (Buffer, Length, Claim.Provision_Epoch, OK);
      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (require-secure-boot ", OK);
      Append_Str (Buffer, Length, (if Claim.Require_Secure_Boot then "true" else "false"), OK);
      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (target-generation ", OK);
      Append_U64 (Buffer, Length, Unsigned_64 (Claim.Target_Generation), OK);
      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (storehouse """, OK);
      Append_Str (Buffer, Length, Claim.Storehouse_URL.Data (1 .. Claim.Storehouse_URL.Length), OK);
      Append_Str (Buffer, Length, """)" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (esp-mib ", OK);
      Append_U64 (Buffer, Length, Claim.Policy.ESP_MiB, OK);
      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
      Append_Str (Buffer, Length, "  (inode-ratio ", OK);
      Append_U64 (Buffer, Length, Unsigned_64 (Claim.Policy.Inode_Ratio), OK);
      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);

      if Claim.Use_Explicit_Disk_Pin then
         Append_Str (Buffer, Length, "  (allow-wipe-other-data ", OK);
         Append_Str (Buffer, Length, (if Claim.Allow_Wipe_Other_Data then "true" else "false"), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "  (pinned-disk" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (number ", OK);
         Append_U64 (Buffer, Length, Unsigned_64 (Claim.Pinned_System_Disk.Number), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (bus ", OK);
         Append_Str (Buffer, Length, Bus_Image (Claim.Pinned_System_Disk.Bus), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (state ", OK);
         Append_Str (Buffer, Length, State_Image (Claim.Pinned_System_Disk.State), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (removable ", OK);
         Append_Str (Buffer, Length, (if Claim.Pinned_System_Disk.Removable then "true" else "false"), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (block-bytes ", OK);
         Append_U64 (Buffer, Length, Unsigned_64 (Claim.Pinned_System_Disk.Block_Bytes), OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (blocks ", OK);
         Append_U64 (Buffer, Length, Claim.Pinned_System_Disk.Blocks, OK);
         Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (model """, OK);
         Append_Str (Buffer, Length,
                     Claim.Pinned_System_Disk.Model.Data (1 .. Claim.Pinned_System_Disk.Model.Length), OK);
         Append_Str (Buffer, Length, """)" & ASCII.LF, OK);
         Append_Str (Buffer, Length, "    (serial """, OK);
         Append_Str (Buffer, Length,
                     Claim.Pinned_System_Disk.Serial.Data (1 .. Claim.Pinned_System_Disk.Serial.Length), OK);
         Append_Str (Buffer, Length, """))" & ASCII.LF, OK);
      end if;

      Append_Str (Buffer, Length, ")" & ASCII.LF, OK);
      if not OK then
         Length := 0;
      end if;
   end Format_Machine_Claim;

   procedure Parse_Machine_Claim
     (Source : String;
      Claim  : out Node_Enrollment.Machine_Claim;
      Status : out Codec_Status)
   is
      Pos      : Positive := 1;
      First    : Positive;
      Last     : Natural;
      OK       : Boolean;
      Val_Hex  : Node_Enrollment.Hex_64;
      Val_U64  : Unsigned_64;
      Val_Bool : Boolean;
      Val_Text : Disk_Policy.Bounded_Text;
      Disk     : Disk_Policy.Inventory_Disk;
      Sub_St   : Codec_Status;
   begin
      Claim := (others => <>);
      Claim.Signature_Verified := False;

      if Source'Length = 0 then
         Status := Codec_Empty;
         return;
      end if;

      Skip_Whitespace (Source, Pos);
      if Pos > Source'Last then
         Status := Codec_Empty;
         return;
      end if;

      Expect_Char (Source, Pos, '(', OK);
      if not OK then
         Status := Codec_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "machine-claim") then
         Status := Codec_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "v1") then
         Status := Codec_Bad_Header;
         return;
      end if;

      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos <= Source'Last + 1);
         pragma Loop_Invariant (not Claim.Signature_Verified);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Codec_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            exit;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Codec_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "hardware-id") then
            Read_Hex_64 (Source, Pos, Val_Hex, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Hardware_ID := Val_Hex;
         elsif Span_Equals (Source, First, Last, "epoch") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Provision_Epoch := Val_U64;
         elsif Span_Equals (Source, First, Last, "require-secure-boot") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Require_Secure_Boot := Val_Bool;
         elsif Span_Equals (Source, First, Last, "target-generation") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 = 0 or else Val_U64 > Unsigned_64 (Unsigned_32'Last) then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Target_Generation := Unsigned_32 (Val_U64);
         elsif Span_Equals (Source, First, Last, "storehouse") then
            Read_Quoted (Source, Pos, Val_Text, OK);
            if not OK or else Val_Text.Length = 0 then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Storehouse_URL := Val_Text;
         elsif Span_Equals (Source, First, Last, "esp-mib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Policy.ESP_MiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "inode-ratio") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 > Unsigned_64 (Unsigned_32'Last) then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Policy.Inode_Ratio := Unsigned_32 (Val_U64);
         elsif Span_Equals (Source, First, Last, "allow-wipe-other-data") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Codec_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Codec_Syntax_Error;
               return;
            end if;
            Claim.Allow_Wipe_Other_Data := Val_Bool;
         elsif Span_Equals (Source, First, Last, "pinned-disk") then
            Parse_Disk_Record (Source, Pos, Disk, Sub_St);
            if Sub_St /= Codec_Valid then
               Status := Sub_St;
               return;
            end if;
            Claim.Use_Explicit_Disk_Pin := True;
            Claim.Pinned_System_Disk    := Disk;
         else
            Status := Codec_Unknown_Key;
            return;
         end if;
      end loop;

      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Last then
         Status := Codec_Syntax_Error;
         return;
      end if;

      if not Node_Enrollment.Is_Hex_64 (Claim.Hardware_ID)
        or else Claim.Hardware_ID = Node_Enrollment.Zero_Hex_64
        or else Claim.Target_Generation = 0
        or else Claim.Storehouse_URL.Length = 0
      then
         Status := Codec_Bad_Value;
         return;
      end if;

      Status := Codec_Valid;
   end Parse_Machine_Claim;

end Provisioning_Codec;
