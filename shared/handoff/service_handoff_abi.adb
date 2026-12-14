------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK implementation of Service_Handoff_ABI codecs, directory
--  validator, constant-time digest comparison, and handoff lifecycle FSM.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Service_Handoff_ABI with SPARK_Mode is

   function Read_LE16 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_16 is
     (Unsigned_16 (Buf (Off))
      or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8));

   function Read_LE32 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_32 is
     (Unsigned_32 (Buf (Off))
      or Shift_Left (Unsigned_32 (Buf (Off + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Off + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Off + 3)), 24));

   function Read_LE64 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_64 is
     (Unsigned_64 (Read_LE32 (Buf, Off))
      or Shift_Left (Unsigned_64 (Read_LE32 (Buf, Off + 4)), 32));

   procedure Write_LE16 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_16) is
   begin
      Buf (Off)     := Unsigned_8 (Val and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Write_LE16;

   procedure Write_LE32 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_32) is
   begin
      Buf (Off)     := Unsigned_8 (Val and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      Buf (Off + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      Buf (Off + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Write_LE32;

   procedure Write_LE64 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_64) is
   begin
      Write_LE32 (Buf, Off, Unsigned_32 (Val and 16#FFFF_FFFF#));
      Write_LE32 (Buf, Off + 4, Unsigned_32 (Shift_Right (Val, 32) and 16#FFFF_FFFF#));
   end Write_LE64;

   function Digests_Equal (A, B : Digest_Bytes) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in Digest_Index loop
         Diff := Diff or (A (I) xor B (I));
         pragma Loop_Invariant
           ((Diff = 0) = (for all J in Digest_Index'First .. I => A (J) = B (J)));
      end loop;
      return Diff = 0;
   end Digests_Equal;

   procedure Encode_Header
     (Buf    : in out Byte_Buffer;
      Header : Capsule_Header)
   is
   begin
      Write_LE64 (Buf, 0, Header.Magic);
      Write_LE16 (Buf, 8, Header.ABI_Major_Ver);
      Write_LE16 (Buf, 10, Header.ABI_Minor_Ver);
      Write_LE32 (Buf, 12, Header.Service_Kind);
      Write_LE32 (Buf, 16, Header.Digest_Alg);
      Write_LE32 (Buf, 20, Header.Flags);
      Write_LE64 (Buf, 24, Header.Generation);
      Write_LE64 (Buf, 32, Header.Total_Bytes);
      Write_LE32 (Buf, 40, Header.Section_Count);
      Write_LE32 (Buf, 44, Header.Dir_Offset);
      Write_LE64 (Buf, 48, Header.Source_PID);
      Write_LE64 (Buf, 56, Header.Timestamp_Ms);
      for I in Digest_Index loop
         Buf (Digest_Field_Offset + I) := Header.Digest (I);
      end loop;
      for Off in Byte_Index range 112 .. 127 loop
         Buf (Off) := 0;
      end loop;
   end Encode_Header;

   procedure Decode_Header
     (Buf    : Byte_Buffer;
      Header : out Capsule_Header;
      Status : out Decode_Status)
   is
      H : Capsule_Header;
   begin
      Header := H;
      if Buf'Length < Header_Bytes then
         Status := Status_Too_Short;
         return;
      end if;

      H.Magic         := Read_LE64 (Buf, 0);
      H.ABI_Major_Ver := Read_LE16 (Buf, 8);
      H.ABI_Minor_Ver := Read_LE16 (Buf, 10);
      H.Service_Kind  := Read_LE32 (Buf, 12);
      H.Digest_Alg    := Read_LE32 (Buf, 16);
      H.Flags         := Read_LE32 (Buf, 20);
      H.Generation    := Read_LE64 (Buf, 24);
      H.Total_Bytes   := Read_LE64 (Buf, 32);
      H.Section_Count := Read_LE32 (Buf, 40);
      H.Dir_Offset    := Read_LE32 (Buf, 44);
      H.Source_PID    := Read_LE64 (Buf, 48);
      H.Timestamp_Ms  := Read_LE64 (Buf, 56);
      for I in Digest_Index loop
         H.Digest (I) := Buf (Digest_Field_Offset + I);
      end loop;

      if H.Magic /= Capsule_Magic then
         Status := Status_Bad_Magic;
         return;
      elsif H.ABI_Major_Ver /= ABI_Major then
         Status := Status_Bad_Version;
         return;
      elsif not Is_Known_Service (H.Service_Kind) then
         Status := Status_Unknown_Service;
         return;
      elsif H.Digest_Alg /= Digest_Alg_SHA384 then
         Status := Status_Unsupported_Digest;
         return;
      elsif H.Dir_Offset /= Header_Bytes then
         Status := Status_Bad_Directory;
         return;
      elsif H.Section_Count > Max_Sections then
         Status := Status_Too_Many_Sections;
         return;
      end if;

      for Off in Byte_Index range 112 .. 127 loop
         if Buf (Off) /= 0 then
            Status := Status_Nonzero_Reserved;
            return;
         end if;
      end loop;

      if Buf'Length < Header_Bytes + Natural (H.Section_Count) * Section_Entry_Bytes
        or else H.Total_Bytes < Directory_End (H.Section_Count)
        or else H.Total_Bytes > Unsigned_64 (Buf'Length)
      then
         Status := Status_Bad_Total_Size;
         return;
      end if;

      Header := H;
      Status := Status_OK;
   end Decode_Header;

   procedure Encode_Section_Entry
     (Buf   : in out Byte_Buffer;
      Index : Section_Slot;
      Item  : Section_Entry)
   is
      Off : constant Byte_Index := Header_Bytes + Index * Section_Entry_Bytes;
   begin
      Write_LE32 (Buf, Off, Item.Kind);
      Write_LE16 (Buf, Off + 4, Item.Version);
      Write_LE16 (Buf, Off + 6, Item.Flags);
      Write_LE64 (Buf, Off + 8, Item.Offset);
      Write_LE64 (Buf, Off + 16, Item.Length);
   end Encode_Section_Entry;

   function Overlaps_Previous
     (Dir   : Section_Directory;
      Count : Natural;
      Item  : Section_Entry) return Boolean
     with Pre => Count <= Max_Sections
   is
      B_Start : constant Unsigned_64 := Item.Offset;
      B_End   : constant Unsigned_64 := Item.Offset + Item.Length;
   begin
      if Item.Length = 0 then
         return False;
      end if;
      for J in 0 .. Count - 1 loop
         if Dir (J).Length > 0 then
            declare
               A_Start : constant Unsigned_64 := Dir (J).Offset;
               A_End   : constant Unsigned_64 := Dir (J).Offset + Dir (J).Length;
            begin
               if A_Start < B_End and then B_Start < A_End then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Overlaps_Previous;

   procedure Decode_And_Validate_Directory
     (Buf    : Byte_Buffer;
      Header : Capsule_Header;
      Dir    : out Section_Directory;
      Status : out Decode_Status)
   is
      Count     : constant Natural := Natural (Header.Section_Count);
      Min_Off   : constant Unsigned_64 := Directory_End (Header.Section_Count);
      Off       : Byte_Index;
      Entry_Rec : Section_Entry;
      Prev      : Section_Directory with Ghost;
   begin
      Dir := [others => (Kind => 0, Version => 1, Flags => 0, Offset => 0, Length => 0)];

      if Count = 0 then
         Status := Status_OK;
         return;
      end if;

      for I in 0 .. Count - 1 loop
         Off := Header_Bytes + I * Section_Entry_Bytes;
         Entry_Rec.Kind    := Read_LE32 (Buf, Off);
         Entry_Rec.Version := Read_LE16 (Buf, Off + 4);
         Entry_Rec.Flags   := Read_LE16 (Buf, Off + 6);
         Entry_Rec.Offset  := Read_LE64 (Buf, Off + 8);
         Entry_Rec.Length  := Read_LE64 (Buf, Off + 16);

         if (Entry_Rec.Offset mod 8) /= 0 then
            Status := Status_Section_Unaligned;
            return;
         end if;

         if Entry_Rec.Offset < Min_Off
           or else Entry_Rec.Offset > Header.Total_Bytes
           or else Entry_Rec.Length > Header.Total_Bytes
           or else Entry_Rec.Offset + Entry_Rec.Length > Header.Total_Bytes
         then
            Status := Status_Section_Out_Of_Bounds;
            return;
         end if;

         if Overlaps_Previous (Dir, I, Entry_Rec) then
            Status := Status_Section_Overlap;
            return;
         end if;

         Prev := Dir;
         Dir (I) := Entry_Rec;
         pragma Assert (for all K in 0 .. I - 1 => Dir (K) = Prev (K));
         pragma Assert (Dir (I) = Entry_Rec);

         pragma Loop_Invariant
           (for all K in 0 .. I =>
              Dir (K).Offset >= Min_Off
              and then Dir (K).Offset <= Header.Total_Bytes
              and then Dir (K).Length <= Header.Total_Bytes
              and then Dir (K).Offset + Dir (K).Length <= Header.Total_Bytes
              and then (Dir (K).Offset mod 8) = 0);
      end loop;

      Status := Status_OK;
   end Decode_And_Validate_Directory;

   procedure Enter_Quiesced_Standby
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
   is
   begin
      if Phase = Phase_Running then
         Phase := Phase_Quiesced_Standby;
         OK := True;
      else
         OK := False;
      end if;
   end Enter_Quiesced_Standby;

   procedure Resume_From_Standby
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
   is
   begin
      if Phase = Phase_Quiesced_Standby then
         Phase := Phase_Running;
         OK := True;
      else
         OK := False;
      end if;
   end Resume_From_Standby;

   procedure Commit_Cutover
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
   is
   begin
      if Phase = Phase_Quiesced_Standby then
         Phase := Phase_Committed;
         OK := True;
      else
         OK := False;
      end if;
   end Commit_Cutover;

end Service_Handoff_ABI;
