------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.Process_Result_Buffers - implementation
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Process_Result_Buffers with SPARK_Mode is

   function Read_U16 (Page : Page_Array; Offset : Natural) return Unsigned_16
   with Pre => Offset <= Page_Bytes - 2;
   function Read_U32 (Page : Page_Array; Offset : Natural) return Unsigned_32
   with Pre => Offset <= Page_Bytes - 4;
   procedure Write_U16 (Page : in out Page_Array; Offset : Natural; Value : Unsigned_16)
   with Pre => Offset <= Page_Bytes - 2;
   procedure Write_U32 (Page : in out Page_Array; Offset : Natural; Value : Unsigned_32)
   with Pre => Offset <= Page_Bytes - 4;

   function Read_U16 (Page : Page_Array; Offset : Natural) return Unsigned_16 is
     (Unsigned_16 (Page (Offset + 1)) or
      Shift_Left (Unsigned_16 (Page (Offset + 2)), 8));

   function Read_U32 (Page : Page_Array; Offset : Natural) return Unsigned_32 is
     (Unsigned_32 (Page (Offset + 1)) or
      Shift_Left (Unsigned_32 (Page (Offset + 2)), 8) or
      Shift_Left (Unsigned_32 (Page (Offset + 3)), 16) or
      Shift_Left (Unsigned_32 (Page (Offset + 4)), 24));

   procedure Write_U16 (Page : in out Page_Array; Offset : Natural; Value : Unsigned_16) is
   begin
      Page (Offset + 1) := Unsigned_8 (Value and 16#FF#);
      Page (Offset + 2) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
   end Write_U16;

   procedure Write_U32 (Page : in out Page_Array; Offset : Natural; Value : Unsigned_32) is
   begin
      Page (Offset + 1) := Unsigned_8 (Value and 16#FF#);
      Page (Offset + 2) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
      Page (Offset + 3) := Unsigned_8 (Shift_Right (Value, 16) and 16#FF#);
      Page (Offset + 4) := Unsigned_8 (Shift_Right (Value, 24) and 16#FF#);
   end Write_U32;

   procedure Initialize (Page : out Page_Array) is
   begin
      Page := [others => 0];
      Page (1) := Magic_0;
      Page (2) := Magic_1;
      Page (3) := Magic_2;
      Page (4) := Magic_3;
      Write_U16 (Page, Version_Offset, Format_Version);
      Write_U16 (Page, Length_Offset, 0);
      Write_U32 (Page, State_Offset, State_Empty);
      Write_U32 (Page, Reserved_Offset, 0);
   end Initialize;

   procedure Write_Value
     (Page     : in out Page_Array;
      Digest   : CuBit.Result_Signatures.Identity;
      Value    : String;
      Accepted : out Boolean)
   is
   begin
      Accepted := False;
      if Value'Length not in 1 .. Maximum_Value_Bytes then
         return;
      end if;
      for K in Value'Range loop
         if not CuBit.Result_Signatures.Printable (Unsigned_8 (Character'Pos (Value (K)))) then
            return;
         end if;
      end loop;
      --  Clear State first, write payload & identity, then publish State last.
      Write_U32 (Page, State_Offset, State_Empty);
      Page (1) := Magic_0;
      Page (2) := Magic_1;
      Page (3) := Magic_2;
      Page (4) := Magic_3;
      Write_U16 (Page, Version_Offset, Format_Version);
      Write_U16 (Page, Length_Offset, Unsigned_16 (Value'Length));
      Write_U32 (Page, Reserved_Offset, 0);
      for I in CuBit.Result_Signatures.Identity_Index loop
         Page (Identity_Offset + I) := Digest (I);
      end loop;
      for K in Value'Range loop
         pragma Loop_Invariant (K - Value'First < Maximum_Value_Bytes);
         Page (Header_Bytes + (K - Value'First) + 1) := Unsigned_8 (Character'Pos (Value (K)));
      end loop;
      Write_U32 (Page, State_Offset, State_Published);
      Accepted := True;
   end Write_Value;

   procedure Read_Value
     (Page     : Page_Array;
      Expected : CuBit.Result_Signatures.Identity;
      Value    : out String;
      Length   : out Value_Length;
      State    : out Buffer_State)
   is
      Raw_State : Unsigned_32;
      Raw_Len   : Natural;
   begin
      Value := [others => ' '];
      Length := 0;
      if Page (1) /= Magic_0 or else Page (2) /= Magic_1
        or else Page (3) /= Magic_2 or else Page (4) /= Magic_3
        or else Read_U16 (Page, Version_Offset) /= Format_Version
        or else Read_U32 (Page, Reserved_Offset) /= 0
      then
         State := Malformed;
         return;
      end if;
      Raw_State := Read_U32 (Page, State_Offset);
      if Raw_State = State_Empty then
         State := Empty;
         return;
      elsif Raw_State /= State_Published then
         State := Malformed;
         return;
      end if;
      Raw_Len := Natural (Read_U16 (Page, Length_Offset));
      if Raw_Len not in 1 .. Maximum_Value_Bytes then
         State := Malformed;
         return;
      end if;
      for I in CuBit.Result_Signatures.Identity_Index loop
         if Page (Identity_Offset + I) /= Expected (I) then
            State := Wrong_Signature;
            return;
         end if;
      end loop;
      for K in 1 .. Raw_Len loop
         declare
            B : constant Unsigned_8 := Page (Header_Bytes + K);
         begin
            if not CuBit.Result_Signatures.Printable (B) then
               Value := [others => ' '];
               State := Malformed;
               return;
            end if;
            Value (K) := Character'Val (B);
         end;
      end loop;
      Length := Raw_Len;
      State := Published;
   end Read_Value;

end CuBit.Process_Result_Buffers;
