with Client_Text_Encoding;
with CuBit.CVIF.Codec;
with CuBit.UI.More_Info_Art;

package body CuBit.UI.Context_Help is
   function Preview (Text : String) return String is
      Limit : constant := Tooltips.MAXIMUM_TEXT;
      First : Integer := Text'First;
      Count : Natural := 0;
   begin
      while First <= Text'Last and then Text (First) <= ' ' loop
         First := First + 1;
      end loop;
      while Count < Limit and then First + Count <= Text'Last
        and then Text (First + Count) >= ' ' and then Text (First + Count) /= ASCII.DEL
      loop
         Count := Count + 1;
      end loop;
      if Count = 0 then
         return "More information";
      elsif Count = Limit and then First + Count <= Text'Last then
         Count := Client_Text_Encoding.Whole_Characters (Text (First .. Text'Last), Limit - 3);
         return Text (First .. First + Count - 1) & "...";
      end if;
      return Text (First .. First + Count - 1);
   end Preview;

   procedure Button
     (C : Canvas; St : in out State.UI_State; Map : in out Controls.Control_Map;
      Tips : in out Tooltips.Tip_Table; Dialog : in out Message_Dialogs.Dialog;
      Art : in out Cache; ID : Controls.Control_ID; Bounds : Rect; Colors : Theme;
      Text : String; Title : String := "More information"; Summary : String := "";
      Activate : Boolean := False)
   is
      use type CuBit.CVIF.Codec.Decode_Status;
      Status : CuBit.CVIF.Codec.Decode_Status;
      Result : Widget_Result;
      Name : constant String := (if Title = "" then "More information" else Title);
   begin
      if Text = "" or else Is_Empty (Input_Rect (C, Bounds)) then
         return;
      end if;
      if not Icons.Is_Loaded (Art.Bubble) then
         Icons.Load_Bytes (Art.Bubble, More_Info_Art.Bytes, Status);
         if Status /= CuBit.CVIF.Codec.OK then
            return;
         end if;
      end if;
      Icons.Icon_Button
        (C, St, Map, ID, Bounds, Bounds, Colors, Art.Bubble, Result,
         Icon_Size => Icon_Size, Quiet => True, Use_Tint => False, Accessible_Name => Name);
      Tooltips.Set (Tips, ID, Preview (if Summary = "" then Text else Summary));
      if (Result.activated or else Activate) and then not Message_Dialogs.Is_Open (Dialog) then
         Message_Dialogs.Open (Dialog, Message_Dialogs.Alert, Name, Text);
         State.Request_Followup_Render (St);
      end if;
   end Button;
end CuBit.UI.Context_Help;
