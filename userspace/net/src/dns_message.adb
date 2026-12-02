pragma Ada_2022;
package body DNS_Message with SPARK_Mode is

   Byte_Bits : constant := 8;
   --  Header flags (RFC 1035 4.1.1, RFC 4035 3.2): byte 2, then byte 3.
   QR_Bit : constant := 16#80#;
   Opcode_Shift : constant := 3;
   Opcode_Mask : constant := 16#0F#;
   AA_Bit : constant := 16#04#;
   TC_Bit : constant := 16#02#;
   RD_Bit : constant := 16#01#;
   RA_Bit : constant := 16#80#;
   AD_Bit : constant := 16#20#;
   CD_Bit : constant := 16#10#;
   Rcode_Mask : constant := 16#0F#;
   --  OPT's TTL (RFC 6891 6.1.3): extended code, version, then DO.
   DO_Bit : constant := 16#8000#;
   IPv4_Bytes : constant := 4;
   IPv6_Bytes : constant := 16;
   SOA_Numbers : constant := 20;

   function U16 (B : Bytes; I : Natural) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (B (I)), Byte_Bits) or Unsigned_16 (B (I + 1)))
   with Pre => I >= B'First and then I < B'Last;

   function U32 (B : Bytes; I : Natural) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (B (I)), 3 * Byte_Bits) or
      Shift_Left (Unsigned_32 (B (I + 1)), 2 * Byte_Bits) or
      Shift_Left (Unsigned_32 (B (I + 2)), Byte_Bits) or Unsigned_32 (B (I + 3)))
   with Pre => I >= B'First and then B'Last >= 3 and then I <= B'Last - 3;

   procedure Decode_Header (Message : Bytes; H : out Header; OK : out Boolean) is
   begin
      H := (others => <>);
      OK := Message'Length >= Header_Size;
      if not OK then
         return;
      end if;
      H := (ID                  => U16 (Message, 0),
            Is_Response         => (Message (2) and QR_Bit) /= 0,
            Operation           => Shift_Right (Message (2), Opcode_Shift) and Opcode_Mask,
            Authoritative       => (Message (2) and AA_Bit) /= 0,
            Truncated           => (Message (2) and TC_Bit) /= 0,
            Recursion_Desired   => (Message (2) and RD_Bit) /= 0,
            Recursion_Available => (Message (3) and RA_Bit) /= 0,
            Authentic_Data      => (Message (3) and AD_Bit) /= 0,
            Checking_Disabled   => (Message (3) and CD_Bit) /= 0,
            Code                => Message (3) and Rcode_Mask,
            Questions           => U16 (Message, 4),
            Answers             => U16 (Message, 6),
            Authorities         => U16 (Message, 8),
            Additionals         => U16 (Message, 10));
   end Decode_Header;

   procedure Decode_Name
     (Message : Bytes; Start : Natural; N : out Name; After : out Natural; OK : out Boolean)
   is
      Pos : Natural := Start;
      --  A pointer must go below this: below the name's start, then below
      --  the last pointer's target. Targets strictly descend, so a chain
      --  of pointers ends.
      Lowest : Natural := Start;
      Written : Natural range 0 .. Maximum_Name_Wire - 1 := 0;
      Jumped : Boolean := False;
      Len : Natural;
   begin
      N := Root;
      After := Start;
      OK := False;
      --  Each step reads a label (at least one octet more of the name,
      --  which is bounded) or follows a pointer (to a lower offset).
      for Step in 1 .. Maximum_Message loop
         pragma Loop_Invariant (if not Jumped then Pos >= Start);
         pragma Loop_Invariant
           (if Jumped then After > Start and then After <= Message'Length);
         pragma Loop_Invariant (Lowest <= Start);
         exit when Pos >= Message'Length;
         Len := Natural (Message (Pos));
         if Len = 0 then
            N.Wire (Written) := 0;
            N.Length := Written + 1;
            if not Jumped then
               After := Pos + 1;
            end if;
            OK := True;
            return;
         elsif Len >= Pointer_Mark then
            exit when Pos >= Message'Length - 1;
            declare
               Target : constant Natural :=
                 (Len - Pointer_Mark) * 2 ** Byte_Bits + Natural (Message (Pos + 1));
            begin
               exit when Target >= Lowest;
               if not Jumped then
                  After := Pos + 2;
                  Jumped := True;
               end if;
               Lowest := Target;
               Pos := Target;
            end;
         elsif Len > Maximum_Label then
            exit;   --  64 .. 191: label types RFC 6891 retired
         else
            exit when Pos + Len >= Message'Length or else
                      Written + 1 + Len > Maximum_Name_Wire - 1;
            N.Wire (Written) := Unsigned_8 (Len);
            for K in 1 .. Len loop
               N.Wire (Written + K) := Message (Pos + K);
            end loop;
            Written := Written + 1 + Len;
            Pos := Pos + 1 + Len;
         end if;
      end loop;
      N := Root;
      After := Start;
      OK := False;
   end Decode_Name;

   function Start (H : Header) return Cursor is
     ((At_Byte => Header_Size, Left => H.Questions, In_Section => Question,
       Later => H.Answers, Then_Authorities => H.Authorities,
       Then_Additionals => H.Additionals, Done => False));

   --  A name in a record's data, which must end within it.
   procedure Data_Name
     (Message : Bytes; At_Byte, Limit : Natural; N : out Name; After : out Natural; OK : out Boolean)
   with Pre  => Message'First = 0 and then Message'Length <= Maximum_Message,
        Post => (if OK then Well_Formed (N) and then After <= Limit)
   is
   begin
      Decode_Name (Message, At_Byte, N, After, OK);
      if OK and then After > Limit then
         OK := False;
         N := Root;
      end if;
   end Data_Name;

   procedure Next
     (Message : Bytes; C : in out Cursor; Entry_Item : out Item; Status : out Walk_Status)
   is
      Owner : Name;
      After : Natural;
      OK : Boolean;
   begin
      Entry_Item := (others => <>);
      Status := Finished;
      if C.Done then
         return;
      end if;
      --  Move past emptied sections (at most three).
      for Steps in 1 .. 3 loop
         exit when C.Left > 0;
         case C.In_Section is
            when Question =>
               C.In_Section := Answer;
               C.Left := C.Later;
            when Answer =>
               C.In_Section := Authority;
               C.Left := C.Then_Authorities;
            when Authority =>
               C.In_Section := Additional;
               C.Left := C.Then_Additionals;
            when Additional =>
               exit;
         end case;
      end loop;
      if C.Left = 0 then
         C.Done := True;
         return;
      end if;
      Status := Malformed;
      Decode_Name (Message, C.At_Byte, Owner, After, OK);
      if not OK then
         C.Done := True;
         return;
      end if;
      Entry_Item.In_Section := C.In_Section;
      Entry_Item.Owner := Owner;
      if C.In_Section = Question then
         if After > Message'Length - Question_Fixed then
            C.Done := True;
            return;
         end if;
         Entry_Item.Of_Type := Type_Code (U16 (Message, After));
         Entry_Item.Of_Class := Class_Code (U16 (Message, After + 2));
         C.At_Byte := After + Question_Fixed;
      else
         if After > Message'Length - Record_Fixed then
            C.Done := True;
            return;
         end if;
         declare
            Data_At : constant Natural := After + Record_Fixed;
            Data_Length : constant Natural := Natural (U16 (Message, After + 8));
            Limit : Natural;
            Inner_After : Natural;
            Good : Boolean;
         begin
            if Data_Length > Message'Length - Data_At then
               C.Done := True;
               return;
            end if;
            Limit := Data_At + Data_Length;
            Entry_Item.Of_Type := Type_Code (U16 (Message, After));
            Entry_Item.Of_Class := Class_Code (U16 (Message, After + 2));
            Entry_Item.TTL := U32 (Message, After + 4);
            Entry_Item.Data_At := Data_At;
            Entry_Item.Data_Length := Data_Length;
            Entry_Item.Kind := Raw;
            if Entry_Item.Of_Type = Type_A and then Data_Length = IPv4_Bytes then
               Entry_Item.Kind := IPv4_Address;
               for K in 0 .. IPv4_Bytes - 1 loop
                  Entry_Item.Address (K) := Message (Data_At + K);
               end loop;
            elsif Entry_Item.Of_Type = Type_AAAA and then Data_Length = IPv6_Bytes then
               Entry_Item.Kind := IPv6_Address;
               for K in 0 .. IPv6_Bytes - 1 loop
                  Entry_Item.Address (K) := Message (Data_At + K);
               end loop;
            elsif Entry_Item.Of_Type in Type_NS | Type_CNAME | Type_PTR and then Data_Length > 0 then
               Data_Name (Message, Data_At, Limit, Entry_Item.Target, Inner_After, Good);
               if Good then
                  Entry_Item.Kind := Domain_Name;
               end if;
            elsif Entry_Item.Of_Type = Type_MX and then Data_Length > 2 then
               Data_Name (Message, Data_At + 2, Limit, Entry_Item.Target, Inner_After, Good);
               if Good then
                  Entry_Item.Kind := Mail_Exchange;
                  Entry_Item.Preference := U16 (Message, Data_At);
               end if;
            elsif Entry_Item.Of_Type = Type_SRV and then Data_Length > 6 then
               Data_Name (Message, Data_At + 6, Limit, Entry_Item.Target, Inner_After, Good);
               if Good then
                  Entry_Item.Kind := Service;
                  Entry_Item.Priority := U16 (Message, Data_At);
                  Entry_Item.Weight := U16 (Message, Data_At + 2);
                  Entry_Item.Port := U16 (Message, Data_At + 4);
               end if;
            elsif Entry_Item.Of_Type = Type_SOA and then Data_Length > SOA_Numbers then
               Data_Name (Message, Data_At, Limit, Entry_Item.Target, Inner_After, Good);
               if Good then
                  Data_Name (Message, Inner_After, Limit, Entry_Item.Responsible, Inner_After, Good);
               end if;
               if Good and then Limit - Inner_After = SOA_Numbers then
                  Entry_Item.Kind := Start_Of_Authority;
                  Entry_Item.Serial := U32 (Message, Inner_After);
                  Entry_Item.Refresh := U32 (Message, Inner_After + 4);
                  Entry_Item.Retry := U32 (Message, Inner_After + 8);
                  Entry_Item.Expire := U32 (Message, Inner_After + 12);
                  Entry_Item.Minimum := U32 (Message, Inner_After + 16);
               else
                  Entry_Item.Target := Root;
                  Entry_Item.Responsible := Root;
               end if;
            elsif Entry_Item.Of_Type = Type_OPT then
               Entry_Item.Kind := EDNS;
               Entry_Item.UDP_Size := Unsigned_16 (Entry_Item.Of_Class);
               Entry_Item.Extended_Code := Unsigned_8 (Shift_Right (Entry_Item.TTL, 3 * Byte_Bits));
               Entry_Item.Version := Unsigned_8 (Shift_Right (Entry_Item.TTL, 2 * Byte_Bits) and 16#FF#);
               Entry_Item.DNSSEC_OK := (Entry_Item.TTL and DO_Bit) /= 0;
            end if;
            C.At_Byte := Limit;
         end;
      end if;
      C.Left := C.Left - 1;
      Status := Read;
   end Next;

   function Allowed (C : Character) return Boolean is
     (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_');

   procedure Encode_Name (Text : String; N : out Name; OK : out Boolean) is
      Written : Natural range 0 .. Maximum_Name_Wire := 0;
      Label_At : Natural range 0 .. Maximum_Name_Wire - 1 := 0;
      Label_Length : Natural range 0 .. Maximum_Label := 0;
   begin
      N := Root;
      OK := False;
      if Text'Length = 0 then
         return;
      elsif Text = "." then
         OK := True;
         return;
      end if;
      Written := 1;   --  the first label's length byte
      for I in Text'Range loop
         pragma Loop_Invariant (Written >= 1 and then Written <= Maximum_Name_Wire - 1);
         pragma Loop_Invariant (Label_At < Written);
         pragma Loop_Invariant (Label_At + Label_Length + 1 = Written);
         if Text (I) = '.' then
            if Label_Length = 0 then
               return;   --  an empty label
            end if;
            N.Wire (Label_At) := Unsigned_8 (Label_Length);
            if I = Text'Last then
               --  The final dot: the root follows.
               N.Wire (Written) := 0;
               N.Length := Written + 1;
               OK := True;
               return;
            end if;
            if Written >= Maximum_Name_Wire - 2 then
               N := Root;
               return;   --  no room for another label and the root
            end if;
            Label_At := Written;
            Label_Length := 0;
            Written := Written + 1;
         elsif Allowed (Text (I)) and then Label_Length < Maximum_Label and then
           Written < Maximum_Name_Wire - 1
         then
            N.Wire (Written) := Character'Pos (Text (I));
            Label_Length := Label_Length + 1;
            Written := Written + 1;
         else
            N := Root;
            return;
         end if;
      end loop;
      if Label_Length = 0 or else Written > Maximum_Name_Wire - 1 then
         N := Root;
         return;
      end if;
      N.Wire (Label_At) := Unsigned_8 (Label_Length);
      N.Wire (Written) := 0;
      N.Length := Written + 1;
      OK := True;
   end Encode_Name;

   procedure Encode_Query
     (ID : Unsigned_16; N : Name; Of_Type : Type_Code; Of_Class : Class_Code;
      Recursion_Desired : Boolean; With_EDNS : Boolean; EDNS_Size : Unsigned_16;
      DNSSEC_OK : Boolean; Checking_Disabled : Boolean;
      Query : out Query_Buffer; Length : out Positive)
   is
      procedure Put_16 (At_Byte : Natural; Value : Unsigned_16)
      with Pre => At_Byte < Query_Bytes - 1;
      procedure Put_16 (At_Byte : Natural; Value : Unsigned_16) is
      begin
         Query (At_Byte) := Unsigned_8 (Shift_Right (Value, Byte_Bits));
         Query (At_Byte + 1) := Unsigned_8 (Value and 16#FF#);
      end Put_16;
      Q : constant Natural := Header_Size + N.Length;   --  after the name
   begin
      Query := [others => 0];
      Put_16 (0, ID);
      Query (2) := (if Recursion_Desired then RD_Bit else 0);
      Query (3) := (if Checking_Disabled then CD_Bit else 0);
      Put_16 (4, 1);
      Put_16 (10, (if With_EDNS then 1 else 0));
      for K in 0 .. N.Length - 1 loop
         Query (Header_Size + K) := N.Wire (K);
      end loop;
      Put_16 (Q, Unsigned_16 (Of_Type));
      Put_16 (Q + 2, Unsigned_16 (Of_Class));
      if With_EDNS then
         --  OPT (RFC 6891 6.1.2): the root, type 41, the payload size as
         --  its class, TTL = extended code 0, version 0, the DO flag; no data.
         Query (Q + Question_Fixed) := 0;
         Put_16 (Q + Question_Fixed + 1, Unsigned_16 (Type_OPT));
         Put_16 (Q + Question_Fixed + 3, EDNS_Size);
         Put_16 (Q + Question_Fixed + 7, (if DNSSEC_OK then DO_Bit else 0));
         Put_16 (Q + Question_Fixed + 9, 0);
      end if;
      Length := Query_Length (N, With_EDNS);
   end Encode_Query;

   procedure To_Text (N : Name; Text : out String; Length : out Text_Length) is
      Count : Natural range 0 .. Maximum_Text := 0;
      P : Natural range 0 .. Maximum_Name_Wire := 0;
      Digit_Base : constant := 10;
      procedure Put (C : Character)
      with Pre  => Count < Maximum_Text and then Text'First = 1 and then Text'Length = Maximum_Text,
           Post => Count = Count'Old + 1;
      procedure Put (C : Character) is
      begin
         Count := Count + 1;
         Text (Count) := C;
      end Put;
   begin
      Text := [others => ' '];
      if N.Length = 1 then
         Text (1) := '.';
         Length := 1;
         return;
      end if;
      --  Each wire octet becomes at most four characters.
      while P < N.Length - 1 loop
         pragma Loop_Invariant (Count <= 4 * P);
         pragma Loop_Invariant (P < N.Length - 1);
         declare
            Label : constant Natural := Natural (N.Wire (P));
            Last : constant Natural := Natural'Min (P + Label, N.Length - 2);
         begin
            exit when Label = 0;
            for K in P + 1 .. Last loop
               pragma Loop_Invariant (Count <= 4 * (K - 1));
               declare
                  B : constant Unsigned_8 := N.Wire (K);
                  C : constant Character := Character'Val (Natural (B));
               begin
                  if C = '.' or else C = '\' then
                     Put ('\');
                     Put (C);
                  elsif B in 16#21# .. 16#7E# then
                     Put (C);
                  else
                     Put ('\');
                     Put (Character'Val (Character'Pos ('0') + Natural (B) / (Digit_Base * Digit_Base)));
                     Put (Character'Val (Character'Pos ('0') + Natural (B) / Digit_Base mod Digit_Base));
                     Put (Character'Val (Character'Pos ('0') + Natural (B) mod Digit_Base));
                  end if;
               end;
            end loop;
            Put ('.');
            exit when Last >= N.Length - 2;
            P := Last + 1;
         end;
      end loop;
      Length := Natural'Max (Count, 1);
   end To_Text;

   function Fold (B : Unsigned_8) return Unsigned_8 is
     (if B in Character'Pos ('A') .. Character'Pos ('Z')
      then B + (Character'Pos ('a') - Character'Pos ('A')) else B);

   function Same (A, B : Name) return Boolean is
     (A.Length = B.Length and then
      (for all K in 0 .. A.Length - 1 => Fold (A.Wire (K)) = Fold (B.Wire (K))));
end DNS_Message;
