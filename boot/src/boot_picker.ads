------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  Themed 3D-beveled GOP interactive generation picker & Help modal (BOOT-001.3).
--  Draws raised/sunken beveled panels, vertical gradients, focus rings, raised
--  shortcut keycaps, and anti-aliased IBM Plex Sans typography blended via
--  CuBit's SPARK-proved Client_Glyph_Blend + Glyph_Gamma.
--  Automatically falls back to a clean UEFI serial/text menu when GOP is absent.
------------------------------------------------------------------------------
pragma Ada_2022;
with Boot_Config;
with CuBit_Trust_Chains;
with UEFI;

package Boot_Picker is

   --  Paint the full-screen Midnight gradient backdrop (call once GOP is active
   --  before muting EFI ConOut so firmware text never clobbers the display).
   procedure Paint_Backdrop (GOP : UEFI.GOP_Info);

   --  Start flicker-free seamless boot splash: preserves firmware's ACPI BGRT
   --  OEM logo untouched when displayed, drawing the glowing CuBit teal/lavender
   --  spinner ring + CuBitOS lockup cleanly underneath. Falls back to the
   --  Midnight gradient + Hero CuBit cube + spinner when no BGRT logo is present.
   procedure Begin_Splash
     (GOP     : UEFI.GOP_Info;
      BGRT    : UEFI.BGRT_Info;
      Caption : String);

   --  Briefly animate the splash spinner while listening for Esc/Space/Arrows
   --  so a user on a timeout=0 seamless system can still summon the Snapshot Picker.
   procedure Poll_Splash_Interrupt
     (Duration_Ms : Natural;
      Interrupted : out Boolean);

   --  Advance whichever spinner is currently active (BGRT splash or status strip).
   procedure Tick_Progress;

   procedure Run
     (Config       : Boot_Config.Manifest;
      Default_Idx  : Boot_Config.Generation_Index;
      SB           : UEFI.Secure_Boot_Info;
      GOP          : UEFI.GOP_Info;
      Rolled_Back  : Boolean;
      Selected_Idx : out Boot_Config.Generation_Index;
      Chosen_Mode  : out Boot_Config.Boot_Mode);

   --  Draw a sleek beveled status strip near the bottom of the GOP screen
   --  during verification and zlib inflation (or update splash caption if active).
   procedure Show_Status (GOP : UEFI.GOP_Info; Message : String);

   --  Draw a centered high-contrast security/error alert card on the GOP display.
   procedure Show_Error
     (GOP    : UEFI.GOP_Info;
      Title  : String;
      Detail : String;
      Hint   : String :=
        "Boot was refused to protect system integrity. Check EFI/CUBIT/BOOT.CCL or power cycle.");

   --  Draw a centered green confirmation card on the GOP display.
   procedure Show_Success (GOP : UEFI.GOP_Info; Title : String; Detail : String);

   --  Interactive 3D-beveled UEFI Setup Mode Secure Boot CA enrollment modal
   --  displaying an explicit Provenance & Trust Chain diagram (with serial
   --  text-console fallback when GOP is absent).
   procedure Prompt_Secure_Boot_Enroll
     (GOP            : UEFI.GOP_Info;
      Chain          : CuBit_Trust_Chains.Trust_Chain;
      CA_Fingerprint : String;
      Accepted       : out Boolean);

end Boot_Picker;
