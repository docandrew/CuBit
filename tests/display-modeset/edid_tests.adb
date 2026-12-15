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

   --  CTA-861-H high-resolution/high-refresh VICs (DCI 4K, 5K2K, 8K, 10K) and
   --  DisplayID 2.0 Type VII 8K + Type IX (0x24) / Type X (0x2A) CVT-RBv1/v2/v3
   --  formula timings (including 10-bit extended refresh up to 540+ Hz).
   procedure Check_CTA861H_And_DisplayID_Formula is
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

      procedure Check_VIC (Code : C.Video_Identification; W, H, Expected_Hz : Positive) is
         K : constant C.Known_Code := C.Code_Timing (Code);
         Hz : Natural;
      begin
         pragma Assert (K.Known, "missing VIC" & Code'Image);
         pragma Assert (K.Timing.Width = W and then K.Timing.Height = H, "size mismatch VIC" & Code'Image);
         Hz := Natural ((E.Refresh_Millihertz (K.Timing) + 500) / 1000);
         pragma Assert (Hz = Expected_Hz, "refresh mismatch VIC" & Code'Image & Hz'Image);
      end Check_VIC;

      CTA_HiRes : C.Block := [others => 0];
      DID_Formula : C.Block := [others => 0];
      DID_RBv3 : C.Block := [others => 0];
      DID_8K : C.Block := [others => 0];
   begin
      --  Direct CTA-861-H VIC spot checks across 720p120, 21:9, 4K, DCI 4K, 5K2K, 8K, 10K.
      Check_VIC (41, 1280, 720, 100);
      Check_VIC (47, 1280, 720, 120);
      Check_VIC (90, 2560, 1080, 60);
      Check_VIC (91, 2560, 1080, 100);
      Check_VIC (92, 2560, 1080, 120);
      Check_VIC (93, 3840, 2160, 24);
      Check_VIC (94, 3840, 2160, 25);
      Check_VIC (114, 3840, 2160, 48);
      Check_VIC (118, 3840, 2160, 120);
      Check_VIC (98, 4096, 2160, 24);
      Check_VIC (102, 4096, 2160, 60);
      Check_VIC (218, 4096, 2160, 100);
      Check_VIC (219, 4096, 2160, 120);
      Check_VIC (125, 5120, 2160, 50);
      Check_VIC (126, 5120, 2160, 60);
      Check_VIC (127, 5120, 2160, 100);
      Check_VIC (193, 5120, 2160, 120);
      Check_VIC (194, 7680, 4320, 24);
      Check_VIC (196, 7680, 4320, 30);
      Check_VIC (198, 7680, 4320, 50);
      Check_VIC (199, 7680, 4320, 60);
      Check_VIC (200, 7680, 4320, 100);
      Check_VIC (201, 7680, 4320, 120);
      Check_VIC (215, 10240, 4320, 60);
      Check_VIC (217, 10240, 4320, 120);

      --  CTA-861 Video Data Block advertising DCI 4K@120 (219), 5K2K@120 (193),
      --  8K@60 (199), 8K@120 (201), and 10K@120 (217).
      CTA_HiRes (0) := 16#02#;
      CTA_HiRes (1) := 16#03#;
      CTA_HiRes (2) := 4 + 6;
      CTA_HiRes (4) := 16#45#;  --  Video Data Block, 5 SVDs
      CTA_HiRes (5) := 219;
      CTA_HiRes (6) := 193;
      CTA_HiRes (7) := 199;
      CTA_HiRes (8) := 201;
      CTA_HiRes (9) := 217;
      Finalize_EDID (CTA_HiRes);

      --  DisplayID 2.0 extension with:
      --   Block 1: Type IX (0x24, 6-byte): 3840x2160 @ 240 Hz CVT-RBv2
      --   Block 2: Type X  (0x2A, 7-byte, rev=0x10):
      --     1) 2560x1440 @ 360 Hz CVT-RBv2 (refresh-1 = 359 = 0x167)
      --     2) 1920x1080 @ 500 Hz CVT-RBv2 (refresh-1 = 499 = 0x1F3)
      --     3) 1920x1080 @ 540 Hz CVT-RBv2 (refresh-1 = 539 = 0x21B)
      --     4) 1920x1080 @ 480 Hz YCbCr 4:2:0-only (0x82) -> must be rejected
      --     5) 1920x1080 @ 480 Hz stereo (0x22) -> must be rejected
      --     6) 1920x1080 @ 480 Hz invalid EVS on RBv2 (0x0A) -> must be rejected
      DID_Formula (0) := 16#70#;
      DID_Formula (1) := 16#20#;
      DID_Formula (2) := (3 + 6) + (3 + 6 * 7);
      DID_Formula (3) := 16#05#;  --  Desktop Gaming
      DID_Formula (4) := 0;
      --  Block 1: Type IX at offset 5
      DID_Formula (5) := 16#24#;
      DID_Formula (6) := 0;
      DID_Formula (7) := 6;
      DID_Formula (8) := 16#02#;  --  CVT-RBv2
      Put_U16 (DID_Formula, 9, 3840 - 1);
      Put_U16 (DID_Formula, 11, 2160 - 1);
      DID_Formula (13) := 240 - 1;
      --  Block 2: Type X (7-byte descriptors, rev bits 6:4 = 1 => 0x10) at offset 14
      DID_Formula (14) := 16#2A#;
      DID_Formula (15) := 16#10#;
      DID_Formula (16) := 42;
      --  Entry 1: 2560x1440 @ 360 Hz RBv2
      DID_Formula (17) := 16#02#;
      Put_U16 (DID_Formula, 18, 2560 - 1);
      Put_U16 (DID_Formula, 20, 1440 - 1);
      DID_Formula (22) := 16#67#;
      DID_Formula (23) := 16#01#;
      --  Entry 2: 1920x1080 @ 500 Hz RBv2
      DID_Formula (24) := 16#02#;
      Put_U16 (DID_Formula, 25, 1920 - 1);
      Put_U16 (DID_Formula, 27, 1080 - 1);
      DID_Formula (29) := 16#F3#;
      DID_Formula (30) := 16#01#;
      --  Entry 3: 1920x1080 @ 540 Hz RBv2
      DID_Formula (31) := 16#02#;
      Put_U16 (DID_Formula, 32, 1920 - 1);
      Put_U16 (DID_Formula, 34, 1080 - 1);
      DID_Formula (36) := 16#1B#;
      DID_Formula (37) := 16#02#;
      --  Entry 4: YCbCr 4:2:0-only (rejected)
      DID_Formula (38) := 16#82#;
      Put_U16 (DID_Formula, 39, 1920 - 1);
      Put_U16 (DID_Formula, 41, 1080 - 1);
      DID_Formula (43) := 16#DF#;
      DID_Formula (44) := 16#01#;
      --  Entry 5: Stereo (rejected)
      DID_Formula (45) := 16#22#;
      Put_U16 (DID_Formula, 46, 1920 - 1);
      Put_U16 (DID_Formula, 48, 1080 - 1);
      DID_Formula (50) := 16#DF#;
      DID_Formula (51) := 16#01#;
      --  Entry 6: EVS on RBv2 (rejected)
      DID_Formula (52) := 16#0A#;
      Put_U16 (DID_Formula, 53, 1920 - 1);
      Put_U16 (DID_Formula, 55, 1080 - 1);
      DID_Formula (57) := 16#DF#;
      DID_Formula (58) := 16#01#;
      Finalize_DisplayID (DID_Formula);

      --  DisplayID 2.0 Type X (8-byte, rev=0x20) CVT-RBv3 with Early VSync,
      --  HBlank=160 + 2*8=176, Alt_Min_VBlank=300us, 3840x2160 @ 240 Hz, plus
      --  an invalid rev=0x30 (9-byte) Type X block that must be skipped cleanly.
      DID_RBv3 (0) := 16#70#;
      DID_RBv3 (1) := 16#21#;
      DID_RBv3 (2) := (3 + 8) + (3 + 9);
      DID_RBv3 (3) := 16#05#;
      DID_RBv3 (4) := 0;
      DID_RBv3 (5) := 16#2A#;
      DID_RBv3 (6) := 16#20#;  --  8-byte descriptor
      DID_RBv3 (7) := 8;
      --  Flags: Formula=3 (RBv3), EVS=1 (0x08), VR_HB=1 (0x10 -> 160px) => 0x1B
      DID_RBv3 (8) := 16#1B#;
      Put_U16 (DID_RBv3, 9, 3840 - 1);
      Put_U16 (DID_RBv3, 11, 2160 - 1);
      DID_RBv3 (13) := 240 - 1;
      --  Byte 6: refresh_hi=0, delta_hblank=2 (bits 4:2 -> 0x08), add_vblank=0
      DID_RBv3 (14) := 16#08#;
      --  Byte 7: alt_min_vblank=1 (300 us)
      DID_RBv3 (15) := 16#01#;
      --  Invalid 9-byte Type X block at offset 16 (skipped)
      DID_RBv3 (16) := 16#2A#;
      DID_RBv3 (17) := 16#30#;
      DID_RBv3 (18) := 9;
      Finalize_DisplayID (DID_RBv3);

      --  DisplayID 2.0 Type VII 8K (7680x4320 @ 60 Hz, 2,376,000 kHz, HBlank=1320).
      DID_8K (0) := 16#70#;
      DID_8K (1) := 16#20#;
      DID_8K (2) := 23;
      DID_8K (3) := 16#02#;
      DID_8K (4) := 0;
      DID_8K (5) := 16#22#;
      DID_8K (6) := 0;
      DID_8K (7) := 20;
      declare
         Raw_Clock : constant Unsigned_32 := 2_376_000 - 1;
      begin
         DID_8K (8) := Unsigned_8 (Raw_Clock and 16#FF#);
         DID_8K (9) := Unsigned_8 (Shift_Right (Raw_Clock, 8) and 16#FF#);
         DID_8K (10) := Unsigned_8 (Shift_Right (Raw_Clock, 16) and 16#FF#);
         DID_8K (11) := 16#80#;
         Put_U16 (DID_8K, 12, 7680 - 1);
         Put_U16 (DID_8K, 14, 1320 - 1);
         Put_U16 (DID_8K, 16, (552 - 1) + 16#8000#);
         Put_U16 (DID_8K, 18, 176 - 1);
         Put_U16 (DID_8K, 20, 4320 - 1);
         Put_U16 (DID_8K, 22, 80 - 1);
         Put_U16 (DID_8K, 24, (16 - 1) + 16#8000#);
         Put_U16 (DID_8K, 26, 20 - 1);
      end;
      Finalize_DisplayID (DID_8K);

      declare
         Exts : constant C.Block_Array (1 .. 4) := [CTA_HiRes, DID_Formula, DID_RBv3, DID_8K];
         List : constant C.Mode_List := C.Modes (UHD_HDMI_Base, Exts);
         Found_4K240_RB2 : Boolean := False;
         Found_4K240_RB3 : Boolean := False;
         Found_1440_360 : Boolean := False;
         Found_1080_500 : Boolean := False;
         Found_1080_540 : Boolean := False;
         Found_1080_480 : Boolean := False;
      begin
         --  CTA-861-H high-res modes admitted from Video Data Block (8K@60 deduped by Type VII).
         pragma Assert (Find (List, 4096, 2160, 118_800) /= 0);
         pragma Assert (Find (List, 5120, 2160, 148_500) /= 0);
         pragma Assert (Find (List, 7680, 4320, 237_600) /= 0);
         pragma Assert (List.Items (Find (List, 7680, 4320, 237_600)).Source = C.DisplayID_Detailed);
         pragma Assert (Find (List, 7680, 4320, 475_200) /= 0);
         pragma Assert (Find (List, 10240, 4320, 594_000) /= 0);

         for I in 1 .. List.Count loop
            declare
               T : constant E.Timing := List.Items (I).Timing;
               mHz : constant Unsigned_64 := E.Refresh_Millihertz (T);
            begin
               pragma Assert (T.Horizontal_Front_Porch + T.Horizontal_Sync_Width <=
                              T.Horizontal_Blank);
               pragma Assert (T.Vertical_Front_Porch + T.Vertical_Sync_Width <=
                              T.Vertical_Blank);
               if T.Width = 3840 and then T.Height = 2160 and then
                 T.Horizontal_Blank = 80 and then mHz in 239_990 .. 240_010
               then
                  Found_4K240_RB2 := True;
                  pragma Assert (T.Vertical_Blank = 269);
               elsif T.Width = 3840 and then T.Height = 2160 and then
                 T.Horizontal_Blank = 176 and then mHz in 239_990 .. 240_020
               then
                  Found_4K240_RB3 := True;
               elsif T.Width = 2560 and then T.Height = 1440 and then mHz in 359_990 .. 360_010 then
                  Found_1440_360 := True;
               elsif T.Width = 1920 and then T.Height = 1080 and then mHz in 499_990 .. 500_010 then
                  Found_1080_500 := True;
                  pragma Assert (T.Clock = 140_300 and then T.Vertical_Blank = 323);
               elsif T.Width = 1920 and then T.Height = 1080 and then mHz in 539_990 .. 540_010 then
                  Found_1080_540 := True;
               elsif T.Width = 1920 and then T.Height = 1080 and then mHz in 479_000 .. 481_000 then
                  Found_1080_480 := True;
               end if;
            end;
         end loop;

         pragma Assert (Found_4K240_RB2);
         pragma Assert (Found_4K240_RB3);
         pragma Assert (Found_1440_360);
         pragma Assert (Found_1080_500);
         pragma Assert (Found_1080_540);
         pragma Assert (not Found_1080_480);
      end;

      Put_Line ("PASS: CTA-861-H (DCI 4K/5K2K/8K/10K) & DisplayID 2.0 Type IX/X (360/500/540Hz)");

      --  HDMI 2.1 HF-EEODB (CTA Extended Tag 0x78) extension count override
      --  and HF-SCDB (Extended Tag 0x79) FRL6 + DSC 1.2a sink capability block.
      declare
         HF_Ext : C.Block := [others => 0];
         Sink   : C.Sink_Limits;
      begin
         HF_Ext (0) := 16#02#;
         HF_Ext (1) := 16#03#;
         HF_Ext (2) := 4 + 3 + 12;
         --  Bytes 4..6: HF-EEODB (Tag=7, Len=2 => 0xE2, ExtTag=0x78, Count=2)
         HF_Ext (4) := 16#E2#;
         HF_Ext (5) := 16#78#;
         HF_Ext (6) := 2;
         --  Bytes 7..18: HF-SCDB (Tag=7, Len=11 => 0xEB, ExtTag=0x79, Resv 0,0,
         --  Ver=1, MaxTMDS=120, SCDC=0x80, FRL=0x60, VRRflags=0, VRRmin=48|VRRmaxHi=0,
         --  VRRmaxLo=240, DSC=0x80)
         HF_Ext (7)  := 16#EB#;
         HF_Ext (8)  := 16#79#;
         HF_Ext (11) := 16#01#;
         HF_Ext (12) := 120;
         HF_Ext (13) := 16#80#;
         HF_Ext (14) := 16#60#;
         HF_Ext (16) := 48;  -- VRRmin = 48 Hz, VRRmax[9:8] = 0
         HF_Ext (17) := 240; -- VRRmax[7:0] = 240 Hz
         HF_Ext (18) := 16#80#;
         --  Bytes 19..26: AMD FreeSync VSDB (Tag=3, Len=7 => 0x67, OUI=1A,00,00,
         --  Ver=2, Flags=0, Min=48, Max=240)
         HF_Ext (2)  := 4 + 3 + 12 + 8;
         HF_Ext (19) := 16#67#;
         HF_Ext (20) := 16#1A#;
         HF_Ext (21) := 16#00#;
         HF_Ext (22) := 16#00#;
         HF_Ext (23) := 16#02#;
         HF_Ext (24) := 16#00#;
         HF_Ext (25) := 48;
         HF_Ext (26) := 240;
         Finalize_EDID (HF_Ext);
         pragma Assert (C.HF_EEODB_Extensions (HF_Ext) = 2);
         pragma Assert (C.HF_EEODB_Extensions (CTA_HiRes) = 0);
         Sink := C.Limits (UHD_HDMI_Base, [1 => HF_Ext]);
         pragma Assert (Sink.HDMI and then Sink.SCDC and then Sink.Max_TMDS = 600_000);
         pragma Assert (Sink.Max_FRL_Rate = 6 and then Sink.DSC_1p2);
         pragma Assert (Sink.VRR_Supported and then Sink.FreeSync_Supported
                        and then Sink.VRR_Min_Hz = 48 and then Sink.VRR_Max_Hz = 240);
         Put_Line ("PASS: HDMI 2.1 HF-EEODB (0x78), HF-SCDB (0x79) & VRR/FreeSync");
      end;
   end Check_CTA861H_And_DisplayID_Formula;
begin
   Check_UHD;
   Check_Listed;
   Check_Others;
   Check_Corruption;
   Check_Overrun;
   Check_DisplayID_And_HDMI21;
   Check_CTA861H_And_DisplayID_Formula;
   for Code in C.Video_Identification loop
      declare
         K : constant C.Known_Code := C.Code_Timing (Code);
      begin
         if K.Known then
            pragma Assert (K.Timing.Horizontal_Front_Porch + K.Timing.Horizontal_Sync_Width <=
                           K.Timing.Horizontal_Blank);
            pragma Assert (K.Timing.Vertical_Front_Porch + K.Timing.Vertical_Sync_Width <=
                           K.Timing.Vertical_Blank);
         end if;
      end;
   end loop;
   Put_Line ("PASS: EDID identity, size, modes and HDMI sink limits");
end EDID_Tests;
