with Interfaces;
with CCL.Host_Values;

--  One Workbench help bubble, independent of the live icon and label.
package CCL.UI_Help with SPARK_Mode is
   Name : constant String := "more-info";
   Binding : constant Interfaces.Unsigned_32 := 16#0002_0018#;
   type Model is private;
   procedure Apply (Item : in out Model; Argument : CCL.Host_Values.Value; Accepted : out Boolean);
   function Text (Item : Model) return String;
   function Visible (Item : Model) return Boolean;
   function Changed (Item : Model) return Boolean;
   procedure Painted (Item : in out Model);
private
   type Model is record
      Content : CCL.Host_Values.Text;
      Dirty : Boolean := False;
   end record;
   function Text (Item : Model) return String is (Item.Content.Data (1 .. Item.Content.Length));
   function Visible (Item : Model) return Boolean is (Item.Content.Length /= 0);
   function Changed (Item : Model) return Boolean is (Item.Dirty);
end CCL.UI_Help;
