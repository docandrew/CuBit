------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and window-tree/security invariants for stateful
--  desktop.svc compositor hot-swap handoff (HOTSWAP-001.4).
--
--  @description
--  Encodes and validates pointer-free compositor sections carried inside a
--  Service_Handoff_ABI ("CBSHND01") FIPS 180-4 SHA-384-sealed capsule
--  (Service_Kind = Service_Desktop):
--    - Sec_Desktop_Display : screen geometry, scale, theme, pointer position,
--                            focus/shell surface IDs, and security invariants
--    - Sec_Desktop_Windows : window geometry, restore bounds, min/max bounds,
--                            owner PID, Trust Domain identity, title, app
--                            manifest identity, and attached surface metadata
--    - Sec_Desktop_ZOrder  : bottom-to-top stacking order with SPARK-proved
--                            Window_Tree_Consistent invariant (no duplicate
--                            window or Z-order IDs, every Z-order entry maps
--                            to a live window, focused window is live & not
--                            minimized)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package Desktop_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   ---------------------------------------------------------------------------
   --  Section Kind Codes & Versioning
   ---------------------------------------------------------------------------
   Sec_Desktop_Display : constant Unsigned_32 := 16#0301#;
   Sec_Desktop_Windows : constant Unsigned_32 := 16#0302#;
   Sec_Desktop_ZOrder  : constant Unsigned_32 := 16#0303#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   ---------------------------------------------------------------------------
   --  Bounded Ceilings & Fixed Wire Sizes
   ---------------------------------------------------------------------------
   Max_Windows       : constant := 256;
   Max_Title_Bytes   : constant := 128;
   Max_Identity_Bytes : constant := 64;
   Max_Screen_Dim    : constant := 16_384;

   Display_Meta_Bytes  : constant := 64;
   Window_Record_Bytes : constant := 320;
   ZOrder_Entry_Bytes  : constant := 8;

   ---------------------------------------------------------------------------
   --  Security & Window Flag Bits
   ---------------------------------------------------------------------------
   Sec_Flag_Domain_Borders      : constant Unsigned_32 := 16#0001#;
   Sec_Flag_Capture_Redaction   : constant Unsigned_32 := 16#0002#;
   Sec_Flag_Trusted_Path_Active : constant Unsigned_32 := 16#0004#;

   Win_Flag_Minimized       : constant Unsigned_32 := 16#0001#;
   Win_Flag_Maximized       : constant Unsigned_32 := 16#0002#;
   Win_Flag_Publication     : constant Unsigned_32 := 16#0004#;
   Win_Flag_Ring_Frames     : constant Unsigned_32 := 16#0008#;
   Win_Flag_Buffer_Attached : constant Unsigned_32 := 16#0010#;

   ---------------------------------------------------------------------------
   --  1. Display & Security Metadata (Sec_Desktop_Display)
   ---------------------------------------------------------------------------
   type Display_Meta is record
      Next_Surface_Id   : Unsigned_64 := 1;
      Focus_Surface_Id  : Unsigned_64 := 0;
      Shell_Surface_Id  : Unsigned_64 := 0;
      Screen_Width      : Unsigned_32 := 0;
      Screen_Height     : Unsigned_32 := 0;
      Scale_Percent     : Unsigned_16 := 100;
      Theme_Mode        : Unsigned_8  := 0; --  0 = Dark, 1 = Light
      Pointer_X         : Unsigned_32 := 0;
      Pointer_Y         : Unsigned_32 := 0;
      Window_Count      : Unsigned_32 := 0;
      ZOrder_Count      : Unsigned_32 := 0;
      Security_Flags    : Unsigned_32 := 0;
   end record;

   procedure Encode_Display_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Display_Meta)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Display_Meta_Bytes - 1;

   procedure Decode_Display_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Display_Meta;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Display_Meta_Bytes - 1,
          Post => (if OK then
                     Meta.Next_Surface_Id >= 1
                     and then Meta.Screen_Width in 1 .. Max_Screen_Dim
                     and then Meta.Screen_Height in 1 .. Max_Screen_Dim
                     and then Meta.Scale_Percent in 50 .. 400
                     and then Meta.Theme_Mode <= 1
                     and then Meta.Window_Count <= Max_Windows
                     and then Meta.ZOrder_Count <= Meta.Window_Count);

   ---------------------------------------------------------------------------
   --  2. Window / Surface Records (Sec_Desktop_Windows)
   ---------------------------------------------------------------------------
   type Window_Record is record
      Surface_Id       : Unsigned_64 := 0;
      Owner_PID        : Unsigned_64 := 0;
      Owner_Domain     : Unsigned_64 := 0;
      X                : Unsigned_32 := 0;
      Y                : Unsigned_32 := 0;
      W                : Unsigned_32 := 0;
      H                : Unsigned_32 := 0;
      Restore_X        : Unsigned_32 := 0;
      Restore_Y        : Unsigned_32 := 0;
      Restore_W        : Unsigned_32 := 0;
      Restore_H        : Unsigned_32 := 0;
      Min_W            : Unsigned_32 := 120;
      Min_H            : Unsigned_32 := 80;
      Max_W            : Unsigned_32 := 0;
      Max_H            : Unsigned_32 := 0;
      State_Flags      : Unsigned_32 := 0;
      Window_Flags     : Unsigned_64 := 0;
      Serial           : Unsigned_64 := 0;
      Task_Order       : Unsigned_64 := 0;
      Buffer_W         : Unsigned_32 := 0;
      Buffer_H         : Unsigned_32 := 0;
      Buffer_Pitch     : Unsigned_32 := 0;
      Buffer_Format    : Unsigned_32 := 0;
      App_Kind         : Unsigned_8  := 0;
      Title_Length     : Natural range 0 .. Max_Title_Bytes := 0;
      Title            : String (1 .. Max_Title_Bytes) := [others => ' '];
      Identity_Length  : Natural range 0 .. Max_Identity_Bytes := 0;
      App_Identity     : String (1 .. Max_Identity_Bytes) := [others => ' '];
   end record;

   type Window_Array is array (Natural range <>) of Window_Record;
   type ZOrder_Array is array (Natural range <>) of Unsigned_64;

   procedure Encode_Window_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Window_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Window_Record_Bytes - 1;

   procedure Decode_Window_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Window_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Window_Record_Bytes - 1,
          Post => (if OK then
                     Item.Surface_Id >= 1
                     and then Item.W <= Max_Screen_Dim
                     and then Item.H <= Max_Screen_Dim);

   ---------------------------------------------------------------------------
   --  3. Proved Window Tree, Z-Order & Focus Consistency Checker
   ---------------------------------------------------------------------------
   function Window_Exists (Windows : Window_Array; Id : Unsigned_64) return Boolean is
     (for some I in Windows'Range => Windows (I).Surface_Id = Id);

   function Focus_Valid
     (Windows  : Window_Array;
      Focus_Id : Unsigned_64) return Boolean is
     (Focus_Id = 0
      or else (for some I in Windows'Range =>
                 Windows (I).Surface_Id = Focus_Id
                 and then (Windows (I).State_Flags and Win_Flag_Minimized) = 0));

   --  Proves that:
   --    1. Every window has Surface_Id in 1 .. Next_Surface_Id - 1
   --    2. No two windows share the same Surface_Id
   --    3. No two Z-order slots share the same Surface_Id
   --    4. Every Z-order entry names an existing window in Windows
   --    5. Focus_Surface_Id is either 0 or a live non-minimized window
   function Window_Tree_Consistent
     (Meta    : Display_Meta;
      Windows : Window_Array;
      ZOrder  : ZOrder_Array) return Boolean
     with Pre  => Windows'Length <= Max_Windows and then ZOrder'Length <= Max_Windows,
          Post => Window_Tree_Consistent'Result =
            (Focus_Valid (Windows, Meta.Focus_Surface_Id)
             and then (for all I in Windows'Range =>
                         Windows (I).Surface_Id >= 1
                         and then Windows (I).Surface_Id < Meta.Next_Surface_Id
                         and then (for all J in Windows'Range =>
                                     (if I /= J then
                                        Windows (I).Surface_Id /= Windows (J).Surface_Id)))
             and then (for all A in ZOrder'Range =>
                         Window_Exists (Windows, ZOrder (A))
                         and then (for all B in ZOrder'Range =>
                                     (if A /= B then ZOrder (A) /= ZOrder (B)))));

end Desktop_Handoff_ABI;
