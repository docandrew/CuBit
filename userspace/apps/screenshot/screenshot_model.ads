------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada Screenshot, Preview, Non-Destructive Vector Markup, Tier-A Smart
--  Background Cutout (corner auto-cutout & flood-fill magic wand with edge
--  feathering), and lossless QOI RGBA encoder for screenshot.app (APP-010.5).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package Screenshot_Model is
   Max_Img_W       : constant Positive := 1280;
   Max_Img_H       : constant Positive := 800;
   Max_Img_Pixels  : constant Positive := Max_Img_W * Max_Img_H;
   Max_Annotations : constant Positive := 64;
   Max_History     : constant Positive := 8;

   type Capture_Mode is (Mode_Region, Mode_Window, Mode_Full_Screen);
   type Markup_Tool  is (Tool_Crop, Tool_Arrow, Tool_Box, Tool_Highlight, Tool_Redact, Tool_Cutout_BG);
   type Zoom_Mode    is (Zoom_Fit, Zoom_100, Zoom_200);
   type Ink_Color    is (Ink_Red, Ink_Amber, Ink_Cobalt, Ink_Emerald, Ink_Black);

   --  Straight-alpha ARGB packed 0xAARRGGBB.
   type Pixel_Array is array (0 .. Max_Img_Pixels - 1) of Unsigned_32;
   type Pixel_Array_Access is access Pixel_Array;

   type Crop_Rect is record
      X, Y : Natural := 0;
      W, H : Natural := 0;
   end record;

   type Annotation_Kind is (Ann_Arrow, Ann_Box, Ann_Highlight, Ann_Redact);

   type Annotation is record
      Active : Boolean := False;
      Kind   : Annotation_Kind := Ann_Arrow;
      Ink    : Ink_Color := Ink_Red;
      X0, Y0 : Natural := 0; --  image-space coordinates
      X1, Y1 : Natural := 0;
   end record;

   type Annotation_Array is array (1 .. Max_Annotations) of Annotation;

   type History_Entry is record
      Active     : Boolean := False;
      Id         : Natural := 0;
      Time_Str   : String (1 .. 8) := "12:24   ";
      Time_Len   : Natural := 5;
      Mode       : Capture_Mode := Mode_Region;
      Width      : Natural := 0;
      Height     : Natural := 0;
      BG_Removed : Boolean := False;
   end record;

   type History_Array is array (1 .. Max_History) of History_Entry;

   type Model_State is record
      Pixels          : Pixel_Array_Access := null;
      Saved_Pixels    : Pixel_Array_Access := null; --  pre-cutout original for instant Undo/Restore
      Img_W           : Natural := 0;
      Img_H           : Natural := 0;
      Has_Image       : Boolean := False;

      Mode            : Capture_Mode := Mode_Region;
      Delay_Sec       : Natural := 0;       --  0, 3, 5, 10
      Tool            : Markup_Tool := Tool_Arrow;
      Ink             : Ink_Color := Ink_Red;
      Zoom            : Zoom_Mode := Zoom_Fit;
      Cutout_Tol      : Natural := 36;      --  RGB channel tolerance (18 / 36 / 60)

      Crop            : Crop_Rect := (0, 0, 0, 0);
      Has_Crop        : Boolean := False;

      Annotations     : Annotation_Array;
      Ann_Count       : Natural := 0;

      BG_Cutout_Done  : Boolean := False;
      Transparent_Pct : Natural := 0;       --  0 .. 100
      Shielded_Policy : Boolean := True;    --  Desktop_Capture_Policy redaction active

      History         : History_Array;
      History_Count   : Natural := 0;
      Selected_Hist   : Natural := 0;
      Next_Cap_Id     : Natural := 1;
      Revision        : Natural := 1;
   end record;

   --  Allocate bounded reusable buffers once and optionally seed a realistic
   --  demo capture with sample markup for instant startup / hosted testing.
   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True);

   --  Ingest a raw BGRA 8888 frame from CuBit.Display_Capture (downsampling
   --  or clamping safely to Max_Img_W x Max_Img_H with zero stack blowup).
   procedure Load_BGRA_Frame
     (M        : in out Model_State;
      BGRA     : Pixel_Array;
      Src_W    : Positive;
      Src_H    : Positive;
      Src_Mode : Capture_Mode;
      Time_Lbl : String := "Now");

   --  Ingest a raw tightly-packed BGRA 8888 frame directly from a mapped
   --  memory loan address (any display resolution, aspect-preserving downscale).
   procedure Load_BGRA_From_Address
     (M        : in out Model_State;
      Base     : System.Address;
      Src_W    : Positive;
      Src_H    : Positive;
      Src_Mode : Capture_Mode;
      Time_Lbl : String := "Now");

   --  Generate a realistic crisp CuBit desktop capture (used for demo/offline/test).
   procedure Capture_Demo
     (M          : in out Model_State;
      Cap_Mode   : Capture_Mode;
      With_Demo_Annotations : Boolean := False);

   --  Annotation & Crop operations (non-destructive until Apply_Crop / Export).
   procedure Add_Annotation
     (M      : in out Model_State;
      Kind   : Annotation_Kind;
      Ink    : Ink_Color;
      X0, Y0 : Natural;
      X1, Y1 : Natural);

   procedure Undo_Annotation (M : in out Model_State; Undone : out Boolean);
   procedure Clear_Annotations (M : in out Model_State);

   procedure Set_Crop (M : in out Model_State; R : Crop_Rect);
   procedure Apply_Crop (M : in out Model_State; Applied : out Boolean);

   --  Tier-A Pure-Ada Smart Background Removal (zero ML weights, <15 ms CPU):
   --  - Auto_Remove_Background: corner-seeded BFS flood-fill + edge feathering.
   --  - Magic_Wand_Remove_At:   click-seeded BFS flood-fill from (SX, SY).
   --  - Restore_Background:     restores pre-cutout alpha/pixels instantaneously.
   procedure Auto_Remove_Background (M : in out Model_State; Changed_Pct : out Natural);
   procedure Magic_Wand_Remove_At
     (M           : in out Model_State;
      SX, SY      : Natural;
      Changed_Pct : out Natural);
   procedure Restore_Background (M : in out Model_State);

   --  Bake all non-destructive annotations (including irreversible black
   --  Redaction blocks) into a target ARGB buffer and encode lossless QOI RGBA!
   procedure Bake_Annotations
     (M   : Model_State;
      Dst : in out Pixel_Array);

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   procedure Encode_QOI
     (M       : Model_State;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean);

   --  Labels & colors.
   function Mode_Label (Mode : Capture_Mode) return String;
   function Tool_Label (Tool : Markup_Tool) return String;
   function Ink_RGB (Ink : Ink_Color) return Unsigned_32;
   function Ink_Label (Ink : Ink_Color) return String;
end Screenshot_Model;
