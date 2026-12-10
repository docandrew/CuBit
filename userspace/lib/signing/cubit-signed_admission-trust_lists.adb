-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Signed_Admission.Revocations;

package body CuBit.Signed_Admission.Trust_Lists with SPARK_Mode => On is

   function Read_U16 (B : Bytes; Pos : File_Index) return Interfaces.Unsigned_16
   with Pre => B'First = 0 and then Pos <= B'Last - 1
   is
      use Interfaces;
   begin
      return Unsigned_16 (B (Pos)) or Shift_Left (Unsigned_16 (B (Pos + 1)), 8);
   end Read_U16;

   function Read_U32 (B : Bytes; Pos : File_Index) return Interfaces.Unsigned_32
   with Pre => B'First = 0 and then Pos <= B'Last - 3
   is
      use Interfaces;
   begin
      return Unsigned_32 (B (Pos))
        or Shift_Left (Unsigned_32 (B (Pos + 1)), 8)
        or Shift_Left (Unsigned_32 (B (Pos + 2)), 16)
        or Shift_Left (Unsigned_32 (B (Pos + 3)), 24);
   end Read_U32;

   procedure Write_U16 (B : in out Bytes; Pos : File_Index; V : Interfaces.Unsigned_16)
   with Pre => B'First = 0 and then Pos <= B'Last - 1
   is
      use Interfaces;
   begin
      B (Pos)     := Unsigned_8 (V and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
   end Write_U16;

   procedure Write_U32 (B : in out Bytes; Pos : File_Index; V : Interfaces.Unsigned_32)
   with Pre => B'First = 0 and then Pos <= B'Last - 3
   is
      use Interfaces;
   begin
      B (Pos)     := Unsigned_8 (V and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      B (Pos + 2) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
      B (Pos + 3) := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
   end Write_U32;

   procedure Decode
     (Blob   : Bytes;
      Store  : out Trust_Store;
      Status : out Decode_Status)
   is
      Pos : File_Index := 0;
      Len : constant File_Index := Blob'Length;

      function Remaining return File_Index is (Len - Pos);

      procedure Read_Digests
        (Count  : out Trust_Revocation_Count;
         Target : out Digest_Array;
         OK     : out Boolean)
      is
         Raw_Count : Interfaces.Unsigned_16;
      begin
         Count := 0;
         Target := [others => [others => 0]];
         OK := False;
         if Remaining < 2 then
            Status := Truncated;
            return;
         end if;
         Raw_Count := Read_U16 (Blob, Pos);
         Pos := Pos + 2;
         if Natural (Raw_Count) > Max_Trust_Revocations then
            Status := Too_Many_Items;
            return;
         end if;
         if Remaining < File_Index (Raw_Count) * Digest_Length then
            Status := Truncated;
            return;
         end if;
         for I in 1 .. Natural (Raw_Count) loop
            for J in Digest'Range loop
               Target (I) (J) := Blob (Pos + J);
            end loop;
            Pos := Pos + Digest_Length;
            if I > 1 and then not Revocations.Less (Target (I - 1), Target (I)) then
               Status := Invalid_Field;
               return;
            end if;
         end loop;
         Count := Natural (Raw_Count);
         OK := True;
      end Read_Digests;

      Anchor_Raw : Interfaces.Unsigned_16;
      Reserved   : Interfaces.Unsigned_16;
      Version    : Interfaces.Unsigned_32;
      OK         : Boolean;
   begin
      Store := (others => <>);
      Status := Truncated;

      if Len < 16 then
         return;
      end if;

      for I in Trust_List_Magic'Range loop
         if Blob (I) /= Trust_List_Magic (I) then
            Status := Bad_Magic;
            return;
         end if;
      end loop;
      Pos := 8;

      Version := Read_U32 (Blob, Pos);
      Pos := Pos + 4;
      if Version /= Trust_List_Version then
         Status := Bad_Version;
         return;
      end if;

      Anchor_Raw := Read_U16 (Blob, Pos);
      Pos := Pos + 2;
      Reserved := Read_U16 (Blob, Pos);
      Pos := Pos + 2;
      if Reserved /= 0 then
         Status := Invalid_Field;
         return;
      end if;
      if Natural (Anchor_Raw) > Max_Trust_Anchors then
         Status := Too_Many_Items;
         return;
      end if;

      for A in 1 .. Natural (Anchor_Raw) loop
         declare
            Kind_Byte    : Byte;
            Ceiling_Byte : Byte;
            Pfx_Count    : Interfaces.Unsigned_16;
            DER_Len      : Interfaces.Unsigned_32;
            First_Pfx    : Prefix_Index;
         begin
            if Remaining < 8 then
               Status := Truncated;
               return;
            end if;
            Kind_Byte := Blob (Pos);
            Ceiling_Byte := Blob (Pos + 1);
            Pfx_Count := Read_U16 (Blob, Pos + 2);
            DER_Len := Read_U32 (Blob, Pos + 4);
            Pos := Pos + 8;

            if Kind_Byte > 4 or else Ceiling_Byte > 2 then
               Status := Invalid_Field;
               return;
            end if;
            if DER_Len < Min_Certificate_Length or else DER_Len > Max_Certificate_Length then
               Status := Invalid_Field;
               return;
            end if;
            if Remaining < File_Index (DER_Len) then
               Status := Truncated;
               return;
            end if;

            Store.Anchors (A).Kind :=
              (case Kind_Byte is
                  when 0 => Release,
                  when 1 => Organisation,
                  when 2 => Device_Local,
                  when 3 => Host_Development,
                  when others => Test);
            Store.Anchors (A).Ceiling :=
              (case Ceiling_Byte is
                  when 0 => Applications_Only,
                  when 1 => Services,
                  when others => Hardware_And_System);
            Store.Anchors (A).Length := X509.N32 (DER_Len);
            Store.Anchors (A).DER := [others => 0];
            for J in 0 .. X509.N32 (DER_Len) - 1 loop
               Store.Anchors (A).DER (J) := Blob (Pos + File_Index (J));
            end loop;
            Pos := Pos + File_Index (DER_Len);

            if Natural (Pfx_Count) > Max_Trust_Prefixes - Store.Prefix_Count then
               Status := Too_Many_Items;
               return;
            end if;
            if Pfx_Count = 0 then
               Store.Anchors (A).First_Prefix := 1;
               Store.Anchors (A).Last_Prefix := 0;
            else
               First_Pfx := Store.Prefix_Count + 1;
               for P in 1 .. Natural (Pfx_Count) loop
                  declare
                     Text_Len : Interfaces.Unsigned_16;
                     Idx      : Prefix_Index;
                  begin
                     if Remaining < 2 then
                        Status := Truncated;
                        return;
                     end if;
                     Text_Len := Read_U16 (Blob, Pos);
                     Pos := Pos + 2;
                     if Text_Len = 0 or else Natural (Text_Len) > Max_Identity_Length then
                        Status := Invalid_Field;
                        return;
                     end if;
                     if Remaining < File_Index (Text_Len) then
                        Status := Truncated;
                        return;
                     end if;
                     Store.Prefix_Count := Store.Prefix_Count + 1;
                     Idx := Store.Prefix_Count;
                     Store.Prefixes (Idx).Length := Natural (Text_Len);
                     Store.Prefixes (Idx).Data := [others => ' '];
                     for C in 1 .. Natural (Text_Len) loop
                        declare
                           Ch : constant Byte := Blob (Pos + File_Index (C - 1));
                        begin
                           if Ch < 32 or else Ch > 126 then
                              Status := Invalid_Field;
                              return;
                           end if;
                           Store.Prefixes (Idx).Data (C) := Character'Val (Ch);
                        end;
                     end loop;
                     Pos := Pos + File_Index (Text_Len);
                  end;
               end loop;
               Store.Anchors (A).First_Prefix := First_Pfx;
               Store.Anchors (A).Last_Prefix := Store.Prefix_Count;
            end if;
            Store.Anchor_Count := A;
         end;
      end loop;

      Read_Digests (Store.Revoked_Key_Count, Store.Revoked_Keys, OK);
      if not OK then
         return;
      end if;
      Read_Digests (Store.Revoked_Cert_Count, Store.Revoked_Certs, OK);
      if not OK then
         return;
      end if;
      Read_Digests (Store.Revoked_Prog_Count, Store.Revoked_Progs, OK);
      if not OK then
         return;
      end if;

      if Pos /= Len then
         Status := Trailing_Bytes;
         return;
      end if;

      Status := Decoded;
   end Decode;

   procedure Add_Anchor
     (Store    : in out Trust_Store;
      Kind     : Builder_Kind;
      Ceiling  : Authority_Ceiling;
      DER      : X509.Byte_Seq;
      Prefix   : Identity_Text;
      Added    : out Boolean)
   is
      A_Idx : Positive;
      P_Idx : Prefix_Index;
   begin
      Added := False;
      if Store.Anchor_Count = Max_Trust_Anchors
        or else Store.Prefix_Count = Max_Trust_Prefixes
        or else Prefix.Length = 0
      then
         return;
      end if;

      Store.Prefix_Count := Store.Prefix_Count + 1;
      P_Idx := Store.Prefix_Count;
      Store.Prefixes (P_Idx) := Prefix;

      Store.Anchor_Count := Store.Anchor_Count + 1;
      A_Idx := Store.Anchor_Count;
      Store.Anchors (A_Idx) :=
        (Kind         => Kind,
         Ceiling      => Ceiling,
         DER          => [others => 0],
         Length       => DER'Length,
         First_Prefix => P_Idx,
         Last_Prefix  => P_Idx);
      for I in X509.N32 range 0 .. DER'Length - 1 loop
         Store.Anchors (A_Idx).DER (I) := DER (I);
      end loop;
      Added := True;
   end Add_Anchor;

   procedure Encode
     (Store  : Trust_Store;
      Output : out Bytes;
      Length : out File_Index;
      OK     : out Boolean)
   is
      Pos : File_Index := 0;
      Cap : constant File_Index := Output'Length;

      function Space (Need : File_Index) return Boolean is
        (Need <= Cap - Pos);

      procedure Write_Digests
        (Count  : Trust_Revocation_Count;
         Source : Digest_Array;
         Done   : out Boolean)
      is
      begin
         Done := False;
         if not Space (2 + File_Index (Count) * Digest_Length) then
            return;
         end if;
         Write_U16 (Output, Pos, Interfaces.Unsigned_16 (Count));
         Pos := Pos + 2;
         for I in 1 .. Count loop
            for J in Digest'Range loop
               Output (Pos + J) := Source (I) (J);
            end loop;
            Pos := Pos + Digest_Length;
         end loop;
         Done := True;
      end Write_Digests;

      Done : Boolean;
   begin
      Output := [others => 0];
      Length := 0;
      OK := False;

      if not Space (16) then
         return;
      end if;
      for I in Trust_List_Magic'Range loop
         Output (I) := Trust_List_Magic (I);
      end loop;
      Write_U32 (Output, 8, Trust_List_Version);
      Write_U16 (Output, 12, Interfaces.Unsigned_16 (Store.Anchor_Count));
      Write_U16 (Output, 14, 0);
      Pos := 16;

      for A in 1 .. Store.Anchor_Count loop
         declare
            Item : Anchor renames Store.Anchors (A);
            Pfx_Count : constant Natural :=
              (if Item.Last_Prefix >= Item.First_Prefix
               then Item.Last_Prefix - Item.First_Prefix + 1
               else 0);
         begin
            if not Space (8 + File_Index (Item.Length)) then
               return;
            end if;
            Output (Pos) :=
              (case Item.Kind is
                  when Release => 0,
                  when Organisation => 1,
                  when Device_Local => 2,
                  when Host_Development => 3,
                  when Test => 4);
            Output (Pos + 1) :=
              (case Item.Ceiling is
                  when Applications_Only => 0,
                  when Services => 1,
                  when Hardware_And_System => 2);
            Write_U16 (Output, Pos + 2, Interfaces.Unsigned_16 (Pfx_Count));
            Write_U32 (Output, Pos + 4, Interfaces.Unsigned_32 (Item.Length));
            Pos := Pos + 8;
            for J in 0 .. Item.Length - 1 loop
               Output (Pos + File_Index (J)) := Item.DER (J);
            end loop;
            Pos := Pos + File_Index (Item.Length);

            if Pfx_Count > 0 then
               if Item.Last_Prefix > Store.Prefix_Count then
                  return;
               end if;
               for P in Item.First_Prefix .. Item.Last_Prefix loop
                  declare
                     Pfx : Identity_Text renames Store.Prefixes (P);
                  begin
                     if not Space (2 + File_Index (Pfx.Length)) then
                        return;
                     end if;
                     Write_U16 (Output, Pos, Interfaces.Unsigned_16 (Pfx.Length));
                     Pos := Pos + 2;
                     for C in 1 .. Pfx.Length loop
                        Output (Pos + File_Index (C - 1)) := Character'Pos (Pfx.Data (C));
                     end loop;
                     Pos := Pos + File_Index (Pfx.Length);
                  end;
               end loop;
            end if;
         end;
      end loop;

      Write_Digests (Store.Revoked_Key_Count, Store.Revoked_Keys, Done);
      if not Done then return; end if;
      Write_Digests (Store.Revoked_Cert_Count, Store.Revoked_Certs, Done);
      if not Done then return; end if;
      Write_Digests (Store.Revoked_Prog_Count, Store.Revoked_Progs, Done);
      if not Done then return; end if;

      Length := Pos;
      OK := True;
   end Encode;

end CuBit.Signed_Admission.Trust_Lists;
