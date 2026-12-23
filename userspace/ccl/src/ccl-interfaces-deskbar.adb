------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Deskbar with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Objects.Catalog.Publication_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked     : CCL.Language.Analysis_Result;
      Types       : CCL.Types.Registry;
      Widget_Type : CCL.Types.Type_Reference;
   begin
      Bound := (others => <>);
      CCL.Language.Analyze (TYPE_SOURCE & "0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Widget_Type := CCL.Types.Find (Types, CCL.Types.Named ("Deskbar_Widget"));
      CCL.Objects.Bind (Types, Widget_Type, WIDGET_KEY, Bound.Widget, Accepted);
   end Define_Types;

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error)
   is
      Bound           : Contracts;
      Accepted        : Boolean;
      Result          : CCL.Objects.Catalog.Publication_Result;
      Descriptor      : CCL.Catalog.Interface_Descriptor;
      Entry_Operation : CCL.Catalog.Operation_Descriptor;

      WIDGET_CONTRACT : constant CCL.Host_Values.Import_Declaration :=
        (Argument => CCL.Host_Values.Object_Value, Argument_Schema => WIDGET_KEY,
         Result => CCL.Host_Values.Boolean_Value,
         Authority => CCL.VM.Control_Authority, others => <>);
      CLEAR_CONTRACT : constant CCL.Host_Values.Import_Declaration :=
        (Argument => CCL.Host_Values.Integer_Value,
         Result => CCL.Host_Values.Boolean_Value,
         Authority => CCL.VM.Control_Authority, others => <>);
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      if Accepted then
         CCL.Catalog.Publish_Schema (Item, Bound.Widget, Result);
         Accepted := Result in CCL.Objects.Catalog.Published | CCL.Objects.Catalog.Already_Published;
      end if;
      if not Accepted then return; end if;
      CCL.Catalog.Define_Interface ("deskbar", 1, 0, DIGEST, Descriptor, Error);
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Define_Host_Operation (Name (Widget), 1, WIDGET_CONTRACT, Entry_Operation, Error);
      end if;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Add_Operation (Descriptor, Entry_Operation, Error);
      end if;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Define_Host_Operation (Name (Clear), 1, CLEAR_CONTRACT, Entry_Operation, Error);
      end if;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Add_Operation (Descriptor, Entry_Operation, Error);
      end if;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
   end Publish;
end CCL.Interfaces.Deskbar;
