package body CCL.UI_Help with SPARK_Mode is
   use type CCL.Host_Values.Value_Kind;
   procedure Apply (Item : in out Model; Argument : CCL.Host_Values.Value; Accepted : out Boolean) is
   begin
      Accepted := Argument.Kind = CCL.Host_Values.Text_Value;
      if Accepted and then Text (Item) /= Argument.Content.Data (1 .. Argument.Content.Length) then
         Item.Content := Argument.Content;
         Item.Dirty := True;
      end if;
   end Apply;
   procedure Painted (Item : in out Model) is
   begin
      Item.Dirty := False;
   end Painted;
end CCL.UI_Help;
