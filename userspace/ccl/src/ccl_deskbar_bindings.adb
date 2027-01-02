------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Deskbar;
with CCL.Objects;
with CCL.Objects.Views;
with CCL_Deskbar;
with CuBit.Failures;

package body CCL_Deskbar_Bindings is
   use type Interfaces.Unsigned_32;
   use type Interfaces.Integer_64;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   package D     renames CCL.Interfaces.Deskbar;
   package Views renames CCL.Objects.Views;

   Widget_Contract : CCL.Objects.Binding;

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean is
     (for some Op in D.Operation => Binding = D.Binding_Of (Op));

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean)
   is
      Error    : CCL.Catalog.Catalog_Error;
      Grant    : CCL.Catalog.Grant_Result;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found    : Boolean;
   begin
      Success := True;
      if not CCL_Deskbar.Available then return; end if;
      D.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;
      CCL.Catalog.Resolve_Schema (Catalog, D.WIDGET_KEY, Widget_Contract);
      Success := CCL.Objects.Is_Bound (Widget_Contract);
      for Op in D.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "deskbar." & D.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, D.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   procedure Invoke
     (Binding  : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Why : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Boolean_Constant (False), Success => False, Why => <>);
      if Binding = D.Binding_Of (D.Widget) then
         declare
            Object   : Views.Snapshot;
            Captured : Boolean := False;
         begin
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Widget_Contract, Argument.Object, Captured);
            end if;
            if not Captured then
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Invalid_Argument, "deskbar.widget: expected a Deskbar_Widget record");
               return;
            end if;
            declare
               Root    : constant Views.Cursor := Views.Root (Object);
               Slot_I  : constant Interfaces.Integer_64 :=
                 CCL.Objects.Integer_Of (Views.Scalar (Object, Views.Field (Object, Root, D.FIELD_SLOT)));
               Icon    : constant String :=
                 Views.Text (Object, Views.Field (Object, Root, D.FIELD_ICON));
               Reading : constant String :=
                 Views.Text (Object, Views.Field (Object, Root, D.FIELD_READING));
               Ribbon  : constant String :=
                 Views.Text (Object, Views.Field (Object, Root, D.FIELD_RIBBON));
               Dot_I   : constant Interfaces.Integer_64 :=
                 CCL.Objects.Integer_Of (Views.Scalar (Object, Views.Field (Object, Root, D.FIELD_DOT_RGB)));
            begin
               if Slot_I < 0 or else Slot_I > 5 then
                  Reply.Why := CCL.Failures.Failed
                    (CCL.Failures.Invalid_Argument, "deskbar.widget: slot must be in 0..5");
                  return;
               end if;
               if Dot_I < 0 or else Dot_I > 16#FF_FFFF# then
                  Reply.Why := CCL.Failures.Failed
                    (CCL.Failures.Invalid_Argument, "deskbar.widget: dot_rgb must be 0 or 24-bit RGB");
                  return;
               end if;
               CCL_Deskbar.Set_Widget
                 (Slot    => Natural (Slot_I),
                  Icon    => Icon,
                  Reading => Reading,
                  Ribbon  => Ribbon,
                  Dot_RGB => Interfaces.Unsigned_32 (Dot_I),
                  Success => Reply.Success,
                  Why     => Why);
               if Reply.Success then
                  Reply.Value := CCL.Host_Values.Boolean_Constant (True);
               else
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               end if;
            end;
         end;
      elsif Binding = D.Binding_Of (D.Clear) then
         if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
         if Argument.Integer = -1 then
            CCL_Deskbar.Clear_Widget (0, Clear_All => True, Success => Reply.Success, Why => Why);
         elsif Argument.Integer in 0 .. 5 then
            CCL_Deskbar.Clear_Widget
              (Natural (Argument.Integer), Clear_All => False,
               Success => Reply.Success, Why => Why);
         else
            Reply.Why := CCL.Failures.Failed
              (CCL.Failures.Invalid_Argument, "deskbar.clear: slot must be 0..5 or -1 (all)");
            return;
         end if;
         if Reply.Success then
            Reply.Value := CCL.Host_Values.Boolean_Constant (True);
         else
            Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
         end if;
      end if;
   end Invoke;
end CCL_Deskbar_Bindings;
