--  EDID catalog: identity, name, size, every mode, HDMI sink limits, and
--  hostile input (every single-bit corruption of every fixture block).
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Monitor_EDID.Catalog;
with EDID_Fixtures; use EDID_Fixtures;
procedure EDID_Tests is
   package C renames CuBit.Monitor_EDID.Catalog;
   package E renames CuBit.Monitor_EDID;
   use type C.Mode_Source;

   function Find (List : C.Mode_List; W, H : Positive; Clock : E.Pixel_Clock_10kHz) return Natural is
   begin
      for I in 1 .. List.Count loop
         if List.Items (I).Timing.Width = W and then List.Items (I).Timing.Height = H and then
           List.Items (I).Timing.Clock = Clock
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   procedure Check_UHD is
      Who : constant C.Identity := C.Identify (UHD_HDMI_Base);
      Size : constant C.Physical_Size := C.Size_Of (UHD_HDMI_Base);
      List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, UHD_HDMI_Extensions);
      Sink : constant C.Sink_Limits := C.Limits (UHD_HDMI_Base, UHD_HDMI_Extensions);
      Preferred : constant Natural := Find (List, 3840, 2160, 59_400);
   begin
      pragma Assert (C.Valid_Checksum (UHD_HDMI_Base));
      pragma Assert (C.Extensions_Declared (UHD_HDMI_Base) = 1);
      pragma Assert (Who.Vendor = "CUB" and then Who.Product = 16#2701# and then
                     Who.Serial = 16#00C0FFEE# and then Who.Year = 2023);
      pragma Assert (Who.Name.Text (1 .. Who.Name.Length) = "CuBit UHD27");
      --  The preferred DTD's millimetres win over the base block's centimetres.
      pragma Assert (Size.Width_MM = 597 and then Size.Height_MM = 336);
      pragma Assert (List.Capacity = C.Capacity (1));
      pragma Assert (Preferred = 1 and then List.Items (1).Preferred and then
                     List.Items (1).Source = C.Base_Detailed);
      pragma Assert (E.Refresh_Millihertz (List.Items (1).Timing) = 60_000);
      --  4K30 DTD, 1080p60 and 1440p60 extension DTDs.
      pragma Assert (Find (List, 3840, 2160, 29_700) /= 0);
      pragma Assert (List.Items (Find (List, 2560, 1440, 24_150)).Source = C.Extension_Detailed);
      pragma Assert (List.Items (Find (List, 1920, 1080, 14_850)).Source = C.Extension_Detailed);
      --  Short codes: VIC 97 and 95 duplicate the DTDs (dropped), VIC 4, 31,
      --  3 and 1 are new; VIC 16 duplicates the 1080p60 DTD.
      pragma Assert (List.Items (Find (List, 1280, 720, 7_425)).Code = 4);
      pragma Assert (List.Items (Find (List, 1920, 1080, 14_850)).Code = 0);
      pragma Assert (Find (List, 720, 480, 2_700) /= 0 and then Find (List, 640, 480, 2_518) /= 0);
      for I in 1 .. List.Count loop
         for J in I + 1 .. List.Count loop
            pragma Assert (not (List.Items (I).Timing.Width = List.Items (J).Timing.Width and then
                                List.Items (I).Timing.Height = List.Items (J).Timing.Height and then
                                List.Items (I).Timing.Clock = List.Items (J).Timing.Clock and then
                                List.Items (I).Timing.Horizontal_Blank =
                                  List.Items (J).Timing.Horizontal_Blank));
         end loop;
      end loop;
      pragma Assert (List.Count = 8);
      pragma Assert (Sink.HDMI and then Sink.SCDC and then Sink.Max_TMDS = 600_000 and then
                     Sink.Max_Pixel_Clock = 600_000);
   end Check_UHD;

   --  Established and standard timings (QEMU's EDID lists these): the DMT
   --  modes CuBit knows are added after the detailed timings and short
   --  codes, duplicates dropped; unknown sizes and unused slots skipped.
   procedure Check_Listed is
      Base : C.Block := UHD_HDMI_Base;
      Std : constant array (0 .. 15) of Unsigned_8 :=
        [16#E1#, 16#C0#, 16#D1#, 16#C0#, 16#D1#, 16#00#, 16#A9#, 16#40#,
         16#B3#, 16#00#, 16#95#, 16#00#, 16#81#, 16#80#, 16#01#, 16#01#];
      List : C.Mode_List (C.Capacity (1));
   begin
      Base (35) := 16#21#;  --  640 x 480 @ 60, 800 x 600 @ 60
      Base (36) := 16#08#;  --  1024 x 768 @ 60
      for I in Std'Range loop
         Base (38 + I) := Std (I);
      end loop;
      C.Collect (Base, UHD_HDMI_Extensions, List);
      pragma Assert (List.Items (Find (List, 800, 600, 4_000)).Source = C.Established);
      pragma Assert (List.Items (Find (List, 1024, 768, 6_500)).Source = C.Established);
      --  640 x 480 @ 60 is VIC 1's timing: the short code came first.
      pragma Assert (List.Items (Find (List, 640, 480, 2_518)).Source = C.Video_Code);
      pragma Assert (List.Items (Find (List, 2048, 1152, 16_200)).Source = C.Standard);
      pragma Assert (List.Items (Find (List, 1920, 1200, 15_400)).Source = C.Standard);
      pragma Assert (List.Items (Find (List, 1600, 1200, 16_200)).Source = C.Standard);
      pragma Assert (List.Items (Find (List, 1680, 1050, 14_625)).Source = C.Standard);
      pragma Assert (List.Items (Find (List, 1440, 900, 10_650)).Source = C.Standard);
      pragma Assert (List.Items (Find (List, 1280, 1024, 10_800)).Source = C.Standard);
      --  1920 x 1080 @ 60 is the extension DTD's: not listed twice.
      pragma Assert (List.Items (Find (List, 1920, 1080, 14_850)).Source = C.Extension_Detailed);
      pragma Assert (List.Count = 8 + 2 + 6);
      --  Every DMT timing is a well-formed progressive mode at its rate.
      for M in C.DMT_Mode loop
         declare
            T : constant E.Timing := C.DMT_Timing (M);
            Hz : constant Natural := Natural ((E.Refresh_Millihertz (T) + 500) / 1000);
         begin
            pragma Assert (T.Horizontal_Front_Porch + T.Horizontal_Sync_Width <= T.Horizontal_Blank);
            pragma Assert (T.Vertical_Front_Porch + T.Vertical_Sync_Width <= T.Vertical_Blank);
            pragma Assert (abs (Hz - C.DMT_Refresh (M)) <= 1, M'Image & Hz'Image);
         end;
      end loop;
      Put_Line ("PASS: EDID established and standard timings (DMT)");
   end Check_Listed;

   procedure Check_Others is
      Old : constant C.Sink_Limits := C.Limits (UHD_HDMI14_Base, UHD_HDMI14_Extensions);
      Panel : constant C.Mode_List := C.Modes (FHD_EDP_Base, FHD_EDP_Extensions);
      Panel_Who : constant C.Identity := C.Identify (FHD_EDP_Base);
      DVI : constant C.Sink_Limits := C.Limits (DVI_1080_Base, DVI_1080_Extensions);
      DVI_Who : constant C.Identity := C.Identify (DVI_1080_Base);
   begin
      pragma Assert (Old.HDMI and then not Old.SCDC and then Old.Max_TMDS = 340_000);
      pragma Assert (Panel.Count = 1 and then Panel.Items (1).Preferred);
      pragma Assert (Panel_Who.Name.Length = 0);
      pragma Assert (C.Size_Of (FHD_EDP_Base).Width_MM = 309);
      pragma Assert (not DVI.HDMI and then DVI.Max_TMDS = 0);
      pragma Assert (DVI_Who.Name.Text (1 .. DVI_Who.Name.Length) = "Old");
   end Check_Others;

   --  Every single-bit corruption of every block: never an exception, and a
   --  corrupted extension contributes nothing (its checksum fails).
   procedure Check_Corruption is
      Base : C.Block;
      Extensions : C.Block_Array := UHD_HDMI_Extensions;
      Clean : constant C.Mode_List := C.Modes (UHD_HDMI_Base, C.Block_Array'(1 .. 0 => <>));
      Count : Natural := 0;
   begin
      for Byte in C.Block'Range loop
         for Bit in 0 .. 7 loop
            Base := UHD_HDMI_Base;
            Base (Byte) := Base (Byte) xor Shift_Left (Unsigned_8 (1), Bit);
            declare
               List : constant C.Mode_List := C.Modes (Base, UHD_HDMI_Extensions);
               Who : constant C.Identity := C.Identify (Base);
               Sink : constant C.Sink_Limits := C.Limits (Base, UHD_HDMI_Extensions);
               Size : constant C.Physical_Size := C.Size_Of (Base);
            begin
               pragma Assert (List.Count <= List.Capacity and then Who.Name.Length <= C.Name_Length);
               pragma Assert (Sink.Max_TMDS = 600_000 and then Size.Width_MM <= E.Dimension_MM'Last);
            end;
            Extensions := UHD_HDMI_Extensions;
            Extensions (1) (Byte) := Extensions (1) (Byte) xor Shift_Left (Unsigned_8 (1), Bit);
            declare
               List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, Extensions);
               Sink : constant C.Sink_Limits := C.Limits (UHD_HDMI_Base, Extensions);
            begin
               pragma Assert (List.Count = Clean.Count and then not Sink.HDMI);
            end;
            Count := Count + 2;
         end loop;
      end loop;
      Put_Line ("PASS: EDID catalog," & Count'Image & " single-bit corruptions");
   end Check_Corruption;

   --  An extension whose data blocks claim more bytes than the collection
   --  holds is cut off at the bad block, never read past it.
   procedure Check_Overrun is
      Extensions : C.Block_Array := UHD_HDMI_Extensions;
      Sum : Unsigned_8 := 0;
   begin
      Extensions (1) (4) := 16#5F#;  --  video block, 31 bytes (past the DTD offset)
      Extensions (1) (127) := 0;
      for B of Extensions (1) loop Sum := Sum + B; end loop;
      Extensions (1) (127) := 0 - Sum;
      declare
         List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, Extensions);
      begin
         pragma Assert (List.Count = 4);  --  two base and two extension DTDs
      end;
   end Check_Overrun;

   --  VESA DisplayID 1.3 Type I (0x03) and DisplayID 2.0 Type VII (0x22)
   --  extensions (> 655.35 MHz pixel clocks, e.g. 4K @ 240 Hz and 1440p @ 240 Hz)
   --  plus HDMI 2.1 HF-VSDB Max_FRL_Rate and DSC 1.2a.
   procedure Check_DisplayID_And_HDMI21 is
      procedure Finalize_EDID (Blk : in out C.Block) is
         Sum : Unsigned_8 := 0;
      begin
         Blk (127) := 0;
         for B of Blk loop
            Sum := Sum + B;
         end loop;
         Blk (127) := 0 - Sum;
      end Finalize_EDID;

      procedure Finalize_DisplayID (Blk : in out C.Block) is
         Len : constant Natural := Natural (Blk (2));
         Sum : Unsigned_8 := 0;
      begin
         Blk (5 + Len) := 0;
         for I in 1 .. 5 + Len loop
            Sum := Sum + Blk (I);
         end loop;
         Blk (5 + Len) := 0 - Sum;
         Finalize_EDID (Blk);
      end Finalize_DisplayID;

      procedure Put_U16 (Blk : in out C.Block; Off : Natural; Val : Natural) is
      begin
         Blk (Off) := Unsigned_8 (Val mod 256);
         Blk (Off + 1) := Unsigned_8 ((Val / 256) mod 256);
      end Put_U16;

      procedure Write_Timing
        (Blk : in out C.Block; Off : Natural; Raw_Clock : Unsigned_32; Flags : Unsigned_8;
         W, HB, HX, HW, H, VB, VX, VW : Positive; H_Pos, V_Pos : Boolean)
      is
         HX_Word : constant Natural := (HX - 1) + (if H_Pos then 16#8000# else 0);
         VX_Word : constant Natural := (VX - 1) + (if V_Pos then 16#8000# else 0);
      begin
         Blk (Off) := Unsigned_8 (Raw_Clock and 16#FF#);
         Blk (Off + 1) := Unsigned_8 (Shift_Right (Raw_Clock, 8) and 16#FF#);
         Blk (Off + 2) := Unsigned_8 (Shift_Right (Raw_Clock, 16) and 16#FF#);
         Blk (Off + 3) := Flags;
         Put_U16 (Blk, Off + 4, W - 1);
         Put_U16 (Blk, Off + 6, HB - 1);
         Put_U16 (Blk, Off + 8, HX_Word);
         Put_U16 (Blk, Off + 10, HW - 1);
         Put_U16 (Blk, Off + 12, H - 1);
         Put_U16 (Blk, Off + 14, VB - 1);
         Put_U16 (Blk, Off + 16, VX_Word);
         Put_U16 (Blk, Off + 18, VW - 1);
      end Write_Timing;

      DID20 : C.Block := [others => 0];
      DID13 : C.Block := [others => 0];
      HDMI21 : C.Block := [others => 0];
   begin
      --  DisplayID 2.0 extension with two Type VII timings:
      --  1) 3840x2160 @ 240 Hz CVT-RBv2 (2,281,440 kHz -> 228,144 x 10 kHz, VFront=251)
      --  2) Interlaced 3840x2160 timing (must be rejected)
      DID20 (0) := 16#70#;
      DID20 (1) := 16#20#;   --  DisplayID 2.0
      DID20 (2) := 43;       --  3-byte header + 40-byte payload (2 timings)
      DID20 (3) := 16#02#;
      DID20 (4) := 0;
      DID20 (5) := 16#22#;   --  Type VII detailed timing block
      DID20 (6) := 0;
      DID20 (7) := 40;
      Write_Timing (DID20, 8, 2_281_440 - 1, 16#80#,
                    3840, 80, 8, 32, 2160, 265, 251, 8, True, False);
      Write_Timing (DID20, 28, 1_000_000 - 1, 16#10#,  --  interlaced bit set
                    3840, 80, 8, 32, 2160, 100, 50, 8, True, False);
      Finalize_DisplayID (DID20);

      --  DisplayID 1.3 extension with Type I timing:
      --  2560x1440 @ 240 Hz (1,001,720 kHz = 100,172 x 10 kHz, VFront=127)
      DID13 (0) := 16#70#;
      DID13 (1) := 16#13#;   --  DisplayID 1.3
      DID13 (2) := 23;       --  3-byte header + 20-byte payload
      DID13 (3) := 16#03#;
      DID13 (4) := 0;
      DID13 (5) := 16#03#;   --  Type I detailed timing block
      DID13 (6) := 0;
      DID13 (7) := 20;
      Write_Timing (DID13, 8, 100_172 - 1, 16#00#,
                    2560, 80, 8, 32, 1440, 141, 127, 8, True, False);
      Finalize_DisplayID (DID13);

      --  CTA-861 extension with HDMI 1.4 LLC VSDB (7 bytes) + HDMI 2.1 HF-VSDB (11 bytes)
      --  HF-VSDB: OUI D8 5D C4, Ver 1, MaxTMDS 120 (600 MHz), Flags 0x80 (SCDC),
      --  Byte 6 = 0x60 (Max_FRL_Rate=6 => 48 Gbps 4L12G), Byte 10 = 0x80 (DSC 1.2a).
      HDMI21 (0) := 16#02#;
      HDMI21 (1) := 16#03#;
      HDMI21 (2) := 4 + 8 + 12;  --  DTD offset after the two VSDBs
      HDMI21 (3) := 0;
      --  HDMI LLC VSDB: tag=3, len=7 -> header 0x67
      HDMI21 (4) := 16#67#;
      HDMI21 (5) := 16#03#; HDMI21 (6) := 16#0C#; HDMI21 (7) := 16#00#;
      HDMI21 (8) := 16#10#; HDMI21 (9) := 16#00#; HDMI21 (10) := 16#00#; HDMI21 (11) := 68;
      --  HDMI Forum VSDB: tag=3, len=11 -> header 0x6B
      HDMI21 (12) := 16#6B#;
      HDMI21 (13) := 16#D8#; HDMI21 (14) := 16#5D#; HDMI21 (15) := 16#C4#;
      HDMI21 (16) := 16#01#;
      HDMI21 (17) := 120;      --  600 MHz TMDS
      HDMI21 (18) := 16#80#;   --  SCDC present
      HDMI21 (19) := 16#60#;   --  Max_FRL_Rate = 6 (48 Gbps)
      HDMI21 (23) := 16#80#;   --  DSC_1p2
      Finalize_EDID (HDMI21);

      declare
         Exts : constant C.Block_Array (1 .. 3) := [HDMI21, DID20, DID13];
         List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, Exts);
         Sink : constant C.Sink_Limits := C.Limits (UHD_HDMI_Base, Exts);
         Idx_4K240 : constant Natural := Find (List, 3840, 2160, 228_144);
         Idx_1440_240 : constant Natural := Find (List, 2560, 1440, 100_172);
      begin
         pragma Assert (Idx_4K240 /= 0);
         pragma Assert (List.Items (Idx_4K240).Source = C.DisplayID_Detailed);
         pragma Assert (List.Items (Idx_4K240).Timing.Vertical_Front_Porch = 251);
         pragma Assert (E.Refresh_Millihertz (List.Items (Idx_4K240).Timing) = 240_000);
         pragma Assert (Idx_1440_240 /= 0);
         pragma Assert (List.Items (Idx_1440_240).Source = C.DisplayID_Detailed);
         pragma Assert (E.Refresh_Millihertz (List.Items (Idx_1440_240).Timing) in 239_990 .. 240_010);
         --  Interlaced DisplayID timing (100_000 x 10 kHz) must not be admitted.
         pragma Assert (Find (List, 3840, 2160, 100_000) = 0);
         --  HDMI 2.1 sink limits.
         pragma Assert (Sink.HDMI and then Sink.SCDC and then Sink.Max_TMDS = 600_000);
         pragma Assert (Sink.Max_FRL_Rate = 6 and then Sink.DSC_1p2);
      end;

      --  Bad DisplayID section checksum (even with valid EDID block checksum) must be skipped.
      declare
         Bad_DID : C.Block := DID20;
      begin
         Bad_DID (5 + Natural (Bad_DID (2))) := Bad_DID (5 + Natural (Bad_DID (2))) xor 1;
         Finalize_EDID (Bad_DID);
         declare
            List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, [1 => Bad_DID]);
         begin
            pragma Assert (Find (List, 3840, 2160, 228_144) = 0);
         end;
      end;

      --  Reserved FRL rate (> 6) must be ignored (stays 0).
      declare
         Bad_FRL : C.Block := HDMI21;
      begin
         Bad_FRL (19) := 16#F0#;
         Finalize_EDID (Bad_FRL);
         declare
            Sink : constant C.Sink_Limits := C.Limits (UHD_HDMI_Base, [1 => Bad_FRL]);
         begin
            pragma Assert (Sink.Max_FRL_Rate = 0 and then Sink.DSC_1p2);
         end;
      end;

      Put_Line ("PASS: DisplayID 1.3/2.0 (4K@240Hz, 1440p@240Hz) and HDMI 2.1 FRL/DSC");
   end Check_DisplayID_And_HDMI21;
begin
   Check_UHD;
   Check_Listed;
   Check_Others;
   Check_Corruption;
   Check_Overrun;
   Check_DisplayID_And_HDMI21;
   for Code in C.Video_Identification loop
      declare
         K : constant C.Known_Code := C.Code_Timing (Code);
      begin
         if K.Known then
            pragma Assert (K.Timing.Horizontal_Front_Porch + K.Timing.Horizontal_Sync_Width <=
                           K.Timing.Horizontal_Blank);
         end if;
      end;
   end loop;
   Put_Line ("PASS: EDID identity, size, modes and HDMI sink limits");
end EDID_Tests;
