with CCL.UI_Help;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CCL.Catalog; use CCL.Catalog;
with CCL.Host_Values; use CCL.Host_Values;
with CCL.Interfaces.Workbench_UI;
with CCL.Language; use CCL.Language;
with CCL.Sessions;
with CCL.UI_Icons;
with CCL_Icon_View;
with CuBit.UI.Symbols;
with CuBit.CVIF.Codec;
with CuBit.UI;

procedure Badge_Tests is
   package View renames CCL_Icon_View;
   package Ops renames CCL.UI_Icons;
   package Codec renames CuBit.CVIF.Codec;
   use type Codec.Decode_Status;
   type Host_State is limited record
      Icon : View.Model;
      Help : CCL.UI_Help.Model;
      Calls : Natural := 0;
   end record;
   procedure Invoke
     (Context : in out Host_State; Binding : Unsigned_32;
      Argument : Value; Reply : out CCL.Host_Values.Call_Result)
   is
      Accepted : Boolean;
   begin
      Context.Calls := Context.Calls + 1;
      if Binding = CCL.UI_Help.Binding then
         CCL.UI_Help.Apply (Context.Help, Argument, Accepted);
         Reply.Value := Boolean_Constant (Accepted);
         Reply.Success := True;
         return;
      end if;
      for Op in Ops.Operation loop
         if Binding = Ops.Binding (Op) then
            View.Apply (Context.Icon, Op, Argument, Accepted);
            Reply.Value := Boolean_Constant (Accepted);
            Reply.Success := True;
            return;
         end if;
      end loop;
      raise Program_Error;
   end Invoke;
   procedure Submit is new CCL.Sessions.Submit_With_Values (Host_State, Invoke);
   Catalog : Interface_Catalog;
   Grants : Granted_Bindings;
   S : CCL.Sessions.Session;
   Host : Host_State;
   Outcome : Interpretation_Result;
   Error : Catalog_Error;
   Resolved : Resolved_Operation;
   Grant : Grant_Result;
   Found : Boolean;
   procedure Run (Source : String; Expected : Boolean := True) is
   begin
      Submit (S, Source, 4096, Grants, Host, Outcome);
      pragma Assert (Outcome.Status = Succeeded and then
        CCL.Sessions.Result_Image (Outcome) =
          (if Expected then "Boolean: true" else "Boolean: false"), Source);
   end Run;

   type Image is array (1 .. 128 * 80) of CuBit.UI.Color;
   Blank : constant Image := [others => 16#DEADBE#];
   Pixels : aliased Image := Blank;
   C : constant CuBit.UI.Canvas :=
     (addr => Pixels'Address, width => 128, height => 80, pitch => 128 * 4, others => <>);
   Base, Previous : Image;
   Edge_Width : Natural;
   procedure Paint is
   begin
      Pixels := Blank;
      View.Draw (Host.Icon, C, (0, 0, View.Width (Host.Icon), 80), CuBit.UI.CuBit_Alloy);
      pragma Assert (not View.Changed (Host.Icon));
   end Paint;
   Pack : Codec.Pack_View;
   Info : Codec.Pack_Entry_Info;
   Status : Codec.Decode_Status;
begin
   Initialize (Catalog);
   Initialize (Grants);
   CCL.Interfaces.Workbench_UI.Publish (Catalog, Error);
   pragma Assert (Error = Catalog_Valid);
   CCL.Sessions.Initialize (S, Catalog);
   Submit (S, "(ui.icon ""mail"")", 4096, Grants, Host, Outcome);
   pragma Assert (Outcome.Status = Host_Authority_Denied and Host.Calls = 0);
   for Op in Ops.Operation loop
      Resolve (Catalog, "ui." & Ops.Name (Op), Resolved, Found);
      pragma Assert (Found);
      Install (Grants, Resolved, Ops.Binding (Op), Grant);
      pragma Assert (Grant = Grant_Added);
   end loop;
   Submit (S, "(ui.badge-count ""42"")", 4096, Grants, Host, Outcome);
   pragma Assert (Outcome.Status = Type_Check_Failed and Host.Calls = 0);
   Submit (S, "(ui.more-info ""Sensor"")", 4096, Grants, Host, Outcome);
   pragma Assert (Outcome.Status = Host_Authority_Denied and Host.Calls = 0);
   Resolve (Catalog, "ui.more-info", Resolved, Found);
   pragma Assert (Found);
   Install (Grants, Resolved, CCL.UI_Help.Binding, Grant);
   pragma Assert (Grant = Grant_Added);
   Submit (S, "(ui.more-info 42)", 4096, Grants, Host, Outcome);
   pragma Assert (Outcome.Status = Type_Check_Failed and Host.Calls = 0);
   Run ("(ui.more-info ""Sensor"")");
   pragma Assert (CCL.UI_Help.Text (Host.Help) = "Sensor" and CCL.UI_Help.Changed (Host.Help));
   CCL.UI_Help.Painted (Host.Help);
   Run ("(ui.more-info ""Sensor"")");
   pragma Assert (not CCL.UI_Help.Changed (Host.Help));
   Run ("(ui.more-info """")");
   pragma Assert (not CCL.UI_Help.Visible (Host.Help) and CCL.UI_Help.Changed (Host.Help));
   Run ("(ui.badge-dot)", False);
   Run ("(ui.icon ""mail"")");
   Edge_Width := View.Width (Host.Icon);
   Paint;
   pragma Assert (Pixels /= Blank);
   Base := Pixels;
   Run ("(ui.badge-count 42)");
   Paint;
   pragma Assert (Pixels /= Base);
   Previous := Pixels;
   Run ("(ui.icon ""mail"")");
   Run ("(ui.badge-count 42)");
   Run ("(ui.icon ""../mail"")", False);
   Run ("(ui.icon-size 65)", False);
   Run ("(ui.badge-percent 101)", False);
   Run ("(ui.badge-symbol ""!!"")", False);
   Run ("(ui.badge-position ""up"")", False);
   Run ("(ui.badge-fill 16777216)", False);
   Run ("(ui.badge-limit 0)", False);
   pragma Assert (not View.Changed (Host.Icon));
   Run ("(ui.badge-count 10)");
   Paint;
   pragma Assert (Pixels = Previous); -- Both compact counts show 9+.
   Run ("(ui.badge-count 0)");
   Paint;
   pragma Assert (Pixels = Base);
   Run ("(ui.badge-percent 0)");
   Paint;
   pragma Assert (View.Width (Host.Icon) > Edge_Width and Pixels /= Base);
   Previous := Pixels;
   Run ("(ui.badge-unknown)");
   Paint;
   pragma Assert (Pixels /= Previous);
   Run ("(ui.badge-side-ink 255)");
   Run ("(ui.badge-compact ""omit"")");
   Paint;
   pragma Assert (View.Width (Host.Icon) = Edge_Width and Pixels = Base);
   Run ("(ui.icon-size 64)");
   Paint;
   Previous := Pixels;
   Run ("(ui.badge-clear)");
   Paint;
   pragma Assert (Pixels /= Previous);
   Base := Pixels;
   Run ("(let ((ok (ui.icon ""mail""))) (let ((big (ui.icon-size 64))) (ui.badge-count 42)))");
   Paint;
   pragma Assert (Pixels /= Base);
   Previous := Pixels;
   Run ("(ui.badge-count 10)");
   Paint;
   pragma Assert (Pixels /= Previous);
   Run ("(ui.badge-limit 5)");
   Run ("(ui.badge-fill 255)");
   Run ("(ui.badge-ink 16777215)");
   Run ("(ui.badge-position ""bottom-left"")");
   Run ("(ui.badge-symbol ""!"")");
   Paint;
   Previous := Pixels;
   Run ("(ui.badge-dot)");
   Paint;
   pragma Assert (Pixels /= Previous and Pixels /= Base);
   Run ("(ui.icon-clear)");
   Paint;
   pragma Assert (Pixels = Blank and View.Width (Host.Icon) = 0);
   Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
   pragma Assert (Status = Codec.OK);
   for I in 1 .. Pack.Icon_Count loop
      Codec.Read_Pack_Entry (CuBit.UI.Symbols.Bytes, Pack, I, Info);
      Run ("(ui.icon """ & Info.Name (1 .. Info.Name_Len) & """)");
      Paint;
      pragma Assert (Pixels /= Blank and View.Width (Host.Icon) = Edge_Width);
   end loop;
   Put_Line ("PASS: CCL badge grants, validation, adaptive pixels and" &
             Pack.Icon_Count'Image & " CVIF icons");
end Badge_Tests;
