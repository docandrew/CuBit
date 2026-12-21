pragma Ada_2022;

package body CuBit.Service_Replacement with SPARK_Mode is

   function Refusal_Of (Word : Unsigned_64) return Refusal is
     (case Word is
        when Refusal'Enum_Rep (Malformed) => Malformed,
        when Refusal'Enum_Rep (Grant_Unavailable) => Grant_Unavailable,
        when Refusal'Enum_Rep (Unknown_Service) => Unknown_Service,
        when Refusal'Enum_Rep (Not_Replaceable) => Not_Replaceable,
        when Refusal'Enum_Rep (Not_Granted) => Not_Granted,
        when Refusal'Enum_Rep (Switch_Off) => Switch_Off,
        when Refusal'Enum_Rep (Unsigned_Refused) => Unsigned_Refused,
        when Refusal'Enum_Rep (Busy) => Busy,
        when Refusal'Enum_Rep (Image_Unreadable) => Image_Unreadable,
        when Refusal'Enum_Rep (Program_Unreadable) => Program_Unreadable,
        when others => Manifest_Changed);

   function Authorize (Facts : Authority_Facts) return Decision is
   begin
      if not Facts.Entry_Known then
         return (Admitted => False, Why => Unknown_Service);
      elsif not Facts.Entry_Replaceable then
         return (Admitted => False, Why => Not_Replaceable);
      elsif not Facts.Requester_Stages then
         return (Admitted => False, Why => Not_Granted);
      elsif not Facts.Switch_On then
         return (Admitted => False, Why => Switch_Off);
      elsif not Signature_Admits (Facts.Signature, Facts.Switch_On) then
         return (Admitted => False, Why => Unsigned_Refused);
      elsif Facts.In_Progress then
         return (Admitted => False, Why => Busy);
      end if;
      return (Admitted => True);
   end Authorize;

   function Authorize_For_Boot (Facts : Authority_Facts) return Decision is
   begin
      if not Facts.Entry_Known then
         return (Admitted => False, Why => Unknown_Service);
      elsif not Facts.Requester_Stages then
         return (Admitted => False, Why => Not_Granted);
      elsif not Facts.Switch_On then
         return (Admitted => False, Why => Switch_Off);
      elsif not Signature_Admits (Facts.Signature, Facts.Switch_On) then
         return (Admitted => False, Why => Unsigned_Refused);
      end if;
      return (Admitted => True);
   end Authorize_For_Boot;

   function Content_Admits
     (Image_Readable, Program_Readable, Same_Manifest : Boolean) return Decision is
   begin
      if not Image_Readable then
         return (Admitted => False, Why => Image_Unreadable);
      elsif not Program_Readable then
         return (Admitted => False, Why => Program_Unreadable);
      elsif not Same_Manifest then
         return (Admitted => False, Why => Manifest_Changed);
      end if;
      return (Admitted => True);
   end Content_Admits;

   procedure Pack_Driver_Name
     (Name  : String;
      Words : out Driver_Name_Words;
      OK    : out Boolean)
   is
      Bytes : array (0 .. 23) of Unsigned_8 := [others => 0];
   begin
      Words := [others => 0];
      OK := False;
      if Name'Length not in 1 .. Max_Generic_Driver_Name then
         return;
      end if;
      for I in Name'Range loop
         if Character'Pos (Name (I)) not in 33 .. 126 then
            return;
         end if;
      end loop;
      Bytes (0) := Unsigned_8 (Name'Length);
      for I in 1 .. Name'Length loop
         Bytes (I) := Character'Pos (Name (Name'First + (I - 1)));
      end loop;
      for W in 1 .. 3 loop
         declare
            Acc : Unsigned_64 := 0;
         begin
            for B in 0 .. 7 loop
               Acc := Acc or Shift_Left (Unsigned_64 (Bytes ((W - 1) * 8 + B)), B * 8);
            end loop;
            Words (W) := Acc;
         end;
      end loop;
      OK := True;
   end Pack_Driver_Name;

   procedure Unpack_Driver_Name
     (Words  : Driver_Name_Words;
      Name   : out Generic_Name_Text;
      Length : out Generic_Name_Length;
      Valid  : out Boolean)
   is
      Bytes : array (0 .. 23) of Unsigned_8 := [others => 0];
      Len   : Unsigned_8;
   begin
      Name := [others => ' '];
      Length := 0;
      Valid := False;
      for W in 1 .. 3 loop
         for B in 0 .. 7 loop
            Bytes ((W - 1) * 8 + B) :=
              Unsigned_8 (Shift_Right (Words (W), B * 8) and 16#FF#);
         end loop;
      end loop;
      Len := Bytes (0);
      if Len not in 1 .. Max_Generic_Driver_Name then
         return;
      end if;
      for I in 1 .. Natural (Len) loop
         if Bytes (I) not in 33 .. 126 then
            return;
         end if;
         Name (I) := Character'Val (Bytes (I));
      end loop;
      for I in Natural (Len) + 1 .. 23 loop
         if Bytes (I) /= 0 then
            Name := [others => ' '];
            return;
         end if;
      end loop;
      Length := Generic_Name_Length (Len);
      Valid := True;
   end Unpack_Driver_Name;

end CuBit.Service_Replacement;
