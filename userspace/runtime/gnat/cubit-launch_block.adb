------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Launch_Block - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Bootstrap_Client;
with CuBit.Launch_Envelopes;
with CuBit.Startup_Tables;

package body CuBit.Launch_Block is

   package LE renames CuBit.Launch_Envelopes;
   package ST renames CuBit.Startup_Tables;

   --  Kept by the start code (userspace/runtime/start/cubit_start.S).
   Block_Length : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_launch_block_length";
   Mapped_Address : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_launch_block_address";

   --  Default boot-module mapping address (checked by tools/check_declarations.py).
   Block_Address : constant := 16#0000_5A00_0000_0000#;
   pragma Unreferenced (Block_Address);

   Loaded  : CuBit.Startup_State.Load_Result := CuBit.Startup_State.Malformed;
   Present : Boolean := False;

   function Outcome return CuBit.Startup_State.Load_Result is (Loaded);
   function Table_Present return Boolean is (Present);

   procedure Load;
   procedure Load is
      Payload : LE.Block_Length;
      First   : Positive;
      Length  : LE.Table_Count;
   begin
      if Block_Length not in 1 .. LE.Maximum_Block_Bytes then
         return;
      end if;
      declare
         Mapped : constant LE.Block (1 .. Natural (Block_Length))
         with Import, Address => System'To_Address (Mapped_Address);
      begin
         LE.Split (Mapped, Payload, First, Length, Present);
         if not Present or else Length = 0 then
            Present := False;
            return;
         end if;
         --  One copy (single fetch): decode, receive any bootstrap handles
         --  from the launcher on self-recv, re-encode, and seal Startup_State.
         declare
            use type ST.Decode_Result;
            use type ST.Capability_Kind;
            use type ST.Entry_State;
            Copy      : constant ST.Bytes (1 .. Length) :=
              [for I in 1 .. Length => Mapped (First + I - 1)];
            Decoded   : ST.Table;
            Dec_Res   : ST.Decode_Result;
            Self_Idx  : ST.Entry_Count;
            Self_Recv : Unsigned_64 := ST.No_Handle;
            Resolved  : Boolean := False;
            Final_Buf : ST.Bytes (1 .. ST.Maximum_Table_Bytes);
            Final_Len : ST.Table_Length := 0;
         begin
            ST.Decode (Copy, Decoded, Dec_Res);
            if Dec_Res /= ST.Decoded then
               CuBit.Startup_State.Load (Copy, Loaded);
               return;
            end if;
            Self_Idx := ST.Find (Decoded, ST.To_Name (ST.Self_Recv_Text));
            if Self_Idx /= 0
              and then Decoded.Entries (Self_Idx).Kind = ST.Endpoint_Recv
              and then Decoded.Entries (Self_Idx).State = ST.Granted
            then
               Self_Recv := Decoded.Entries (Self_Idx).Handle;
            end if;
            CuBit.Bootstrap_Client.Receive_Table (Self_Recv, Decoded, Resolved);
            if not Resolved then
               Loaded := CuBit.Startup_State.Incomplete;
               return;
            end if;
            ST.Encode (Decoded, Final_Buf, Final_Len);
            CuBit.Startup_State.Load (Final_Buf (1 .. Final_Len), Loaded);
         end;
      end;
   end Load;

begin
   Load;
end CuBit.Launch_Block;
