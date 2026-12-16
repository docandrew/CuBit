-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- AArch64 VMSAv8-64 4 KiB-granule debug-view page-table walk (DBG-001).
--
-- @description
-- A page is viewable when every level of the target's TTBR0 tables maps it
-- valid and EL0-accessible, and the leaf (4 KiB L3 page or 2 MiB L2 block)
-- has AF=1, AP[1]=1 (EL0), and AttrIndx = ATTR_NORMAL_WB (1, normal
-- write-back). Device memory (AttrIndx=0) and non-cacheable/WC (AttrIndx=2)
-- are refused as Not_Write_Back.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Debug_View_Walk with SPARK_Mode, Pure is
   type Level is (P4_Level, P3_Level, P2_Level, P1_Level);
   subtype Table_Index is Natural range 0 .. 511;

   Page_Size          : constant Unsigned_64 := 4096;
   Large_Page_Size    : constant Unsigned_64 := 16#20_0000#;
   User_Limit         : constant Unsigned_64 := 16#0000_8000_0000_0000#;
   Valid_Bit          : constant Unsigned_64 := 2 ** 0;
   Table_Or_Page_Bit  : constant Unsigned_64 := 2 ** 1;
   Attr_Mask          : constant Unsigned_64 := 16#1C#;     --  bits [4:2]
   Attr_Normal_WB     : constant Unsigned_64 := 16#04#;     --  AttrIndx = 1
   AP_User_Bit        : constant Unsigned_64 := 2 ** 6;
   AF_Bit             : constant Unsigned_64 := 2 ** 10;
   APTable_NoUser_Bit : constant Unsigned_64 := 2 ** 62;
   Frame_Mask         : constant Unsigned_64 := 16#0000_FFFF_FFFF_F000#;
   Large_Frame_Mask   : constant Unsigned_64 := 16#0000_FFFF_FFE0_0000#;
   Large_Offset_Mask  : constant Unsigned_64 := 16#1F_F000#;

   Table_Req : constant Unsigned_64 := Valid_Bit or Table_Or_Page_Bit;
   Leaf_Req  : constant Unsigned_64 := Valid_Bit or AP_User_Bit or AF_Bit;

   type Verdict is (Viewable, Unmapped, Not_Write_Back);

   type Result is record
      Frame : Unsigned_64 := 0;
      Kind  : Verdict := Unmapped;
      Leaf  : Unsigned_64 := 0;
      Large : Boolean := False;
   end record;

   function RAM_Page (Frame, Physical_Last : Unsigned_64) return Boolean is
     (Frame /= 0 and then Frame mod Page_Size = 0 and then
      Frame <= Physical_Last and then Page_Size - 1 <= Physical_Last - Frame);

   pragma Warnings (Off, "formal parameter * is not referenced");
   function Write_Back (Word : Unsigned_64; Large : Boolean) return Boolean is
     ((Word and Attr_Mask) = Attr_Normal_WB);
   pragma Warnings (On, "formal parameter * is not referenced");

   function Leaf_Frame (Word, Address : Unsigned_64; Large : Boolean) return Unsigned_64 is
     (if Large then (Word and Large_Frame_Mask) + (Address and Large_Offset_Mask)
      else Word and Frame_Mask)
   with Post => Leaf_Frame'Result mod Page_Size = 0;

   generic
      with procedure Read_Entry
        (Table_Frame : Unsigned_64; Index : Table_Index; Word : out Unsigned_64);
   function Walk (Root, Address, Physical_Last : Unsigned_64) return Result
     with Post =>
       (if Walk'Result.Kind = Viewable then
          Address < User_Limit and then RAM_Page (Walk'Result.Frame, Physical_Last)
          and then (Walk'Result.Leaf and Leaf_Req) = Leaf_Req
          and then Write_Back (Walk'Result.Leaf, Walk'Result.Large)
          and then Walk'Result.Frame = Leaf_Frame (Walk'Result.Leaf, Address, Walk'Result.Large)
        else Walk'Result.Frame = 0);
end Debug_View_Walk;
