------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved, aerospace jump-forward-table VT500/xterm parser.
--
--  @description
--  Implements the complete Paul Williams VT500 14-state machine using a single
--  compile-time L1d-resident packed transition table (14 x 256 = 3,584 bytes,
--  each byte encoding (Next_State << 4) | Action) paired with an AVX2
--  Ground-state printable-ASCII bulk scanner (VT_Scanner) that feeds entire
--  runs straight to the consumer with zero per-byte state transitions.
--
--  Zero dynamic allocation. All CSI parameter arrays, intermediate buffers,
--  OSC string buffers, and incremental RFC 3629 UTF-8 state are statically
--  bounded and proved free of overflow/index errors in SPARK.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with VT_Scanner; use VT_Scanner;

package VT_Parser with SPARK_Mode => On is

   Max_Params        : constant := 16;
   Max_Intermediates : constant := 4;
   Max_OSC_Bytes     : constant := 2_048;

   subtype Param_Count        is Natural range 0 .. Max_Params;
   subtype Param_Index        is Natural range 0 .. Max_Params - 1;
   subtype Intermediate_Count is Natural range 0 .. Max_Intermediates;
   subtype Intermediate_Index is Natural range 0 .. Max_Intermediates - 1;
   subtype OSC_Length         is Natural range 0 .. Max_OSC_Bytes;

   type Param_Array        is array (Param_Index) of Unsigned_16;
   type Param_Flag_Array   is array (Param_Index) of Boolean;
   type Intermediate_Array is array (Intermediate_Index) of Unsigned_8;
   type OSC_Buffer         is array (0 .. Max_OSC_Bytes - 1) of Unsigned_8;

   --  Paul Williams VT500 14-state machine (fits in 4 bits: 0 .. 13).
   type State_Kind is
     (Ground,
      Escape,
      Escape_Intermediate,
      CSI_Entry,
      CSI_Param,
      CSI_Intermediate,
      CSI_Ignore,
      DCS_Entry,
      DCS_Param,
      DCS_Intermediate,
      DCS_Passthrough,
      DCS_Ignore,
      OSC_String,
      SOS_PM_APC_String);

   type Parser_State is record
      State            : State_Kind := Ground;
      Params           : Param_Array := [others => 0];
      --  True if param I was separated by ':' (subparameter, e.g. 38:2:r:g:b).
      Is_Subparam      : Param_Flag_Array := [others => False];
      Param_Len        : Param_Count := 0;
      Has_Param_Digit  : Boolean := False;
      Private_Marker   : Unsigned_8 := 0;  --  0, '<', '=', '>', '?'
      Intermediates    : Intermediate_Array := [others => 0];
      Inter_Len        : Intermediate_Count := 0;
      Inter_Overflow   : Boolean := False;
      OSC_Buf          : OSC_Buffer := [others => 0];
      OSC_Len          : OSC_Length := 0;
      --  Incremental RFC 3629 UTF-8 decoder state (only active in Ground).
      UTF8_Codepoint   : Unsigned_32 := 0;
      UTF8_Remaining   : Natural range 0 .. 3 := 0;
      UTF8_Min_CP      : Unsigned_32 := 0;
   end record;

   procedure Reset (P : out Parser_State);

   generic
      type Consumer_State is limited private;
      --  Bulk pure-printable ASCII slice (every byte in 0x20 .. 0x7E).
      with procedure On_ASCII_Run
        (C    : in out Consumer_State;
         Data : Byte_Array;
         From : Natural;
         Len  : Positive);
      --  Single decoded Unicode codepoint (from UTF-8 or single ASCII fallback).
      with procedure On_Print
        (C  : in out Consumer_State;
         CP : Unsigned_32);
      --  C0/C1 control execution (BEL, BS, HT, LF, VT, FF, CR, etc.).
      with procedure On_Execute
        (C    : in out Consumer_State;
         Byte : Unsigned_8);
      --  ESC final dispatch.
      with procedure On_Esc
        (C             : in out Consumer_State;
         Intermediates : Intermediate_Array;
         Inter_Len     : Intermediate_Count;
         Final         : Unsigned_8);
      --  CSI final dispatch (e.g. SGR 'm', CUP 'H', ED 'J', EL 'K', SM/RM 'h'/'l').
      with procedure On_CSI
        (C              : in out Consumer_State;
         Private_Marker : Unsigned_8;
         Params         : Param_Array;
         Is_Subparam    : Param_Flag_Array;
         Param_Len      : Param_Count;
         Intermediates  : Intermediate_Array;
         Inter_Len      : Intermediate_Count;
         Final          : Unsigned_8);
      --  Complete OSC payload (terminated by BEL, ESC \, or 0x9C).
      with procedure On_OSC
        (C   : in out Consumer_State;
         Buf : OSC_Buffer;
         Len : OSC_Length);
   procedure Feed
     (P    : in out Parser_State;
      C    : in out Consumer_State;
      Data : Byte_Array)
   with Pre => Data'Length = 0 or else Data'Last < Natural'Last;

end VT_Parser;
