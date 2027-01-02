with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Snapshots;
with CCL.Objects;
with CCL.Objects.Views;
with CCL_Snapshots;
with CuBit.Failures;

package body CCL_Snapshot_Bindings is
   use Interfaces;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;

   package S renames CCL.Interfaces.Snapshots;
   package Views renames CCL.Objects.Views;

   Contracts : S.Contracts;

   function Handles (Binding : Unsigned_32) return Boolean is
     (for some Op in S.Operation => Binding = S.Binding_Of (Op));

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
      if not CCL_Snapshots.Available then
         return;
      end if;
      S.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;

      CCL.Catalog.Resolve_Schema (Catalog, S.STATUS_KEY, Contracts.Status);
      CCL.Catalog.Resolve_Schema (Catalog, S.INFO_KEY, Contracts.Info);
      CCL.Catalog.Resolve_Schema (Catalog, S.LIST_KEY, Contracts.List);
      CCL.Catalog.Resolve_Schema (Catalog, S.SWITCH_KEY, Contracts.Switch);
      CCL.Catalog.Resolve_Schema (Catalog, S.GC_KEY, Contracts.GC);
      CCL.Catalog.Resolve_Schema (Catalog, S.ACTIVATE_KEY, Contracts.Activate);
      CCL.Catalog.Resolve_Schema (Catalog, S.TEXT_KEY, Contracts.Text);
      Success :=
        CCL.Objects.Is_Bound (Contracts.Status) and then
        CCL.Objects.Is_Bound (Contracts.Info) and then
        CCL.Objects.Is_Bound (Contracts.List) and then
        CCL.Objects.Is_Bound (Contracts.Switch) and then
        CCL.Objects.Is_Bound (Contracts.GC) and then
        CCL.Objects.Is_Bound (Contracts.Activate) and then
        CCL.Objects.Is_Bound (Contracts.Text);

      for Op in S.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "snapshots." & S.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, S.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   procedure Invoke
     (Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Image : CCL.Objects.Image;
      Built : Boolean := False;
      Op    : S.Operation := S.Status;
      Found : Boolean := False;
      Why   : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      for Candidate in S.Operation loop
         if Binding = S.Binding_Of (Candidate) then
            Op := Candidate;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then return; end if;

      case Op is
         when S.Status =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               Cur, Lat, Rem_S : Integer_64;
               Try_A : Boolean;
            begin
               CCL_Snapshots.Status (Cur, Lat, Try_A, Rem_S, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Status_Value (Contracts.Status, Cur, Lat, Try_A, Rem_S, Image, Built);
            end;

         when S.List =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               Entries : S.Snapshot_Entry_Array (1 .. S.MAX_ENTRIES);
               Count   : Natural := 0;
            begin
               CCL_Snapshots.List (Entries, Count, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.List_Value (Contracts.List, Entries (1 .. Count), Image, Built);
            end;

         when S.Show =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               Text : String (1 .. 8_192);
               Len  : Natural := 0;
            begin
               CCL_Snapshots.Show (Argument.Integer, Text, Len, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Text_Value (Contracts.Text, Text (1 .. Len), Image, Built);
            end;

         when S.Diff =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               Text : String (1 .. 8_192);
               Len  : Natural := 0;
            begin
               CCL_Snapshots.Diff (Argument.Integer, Text, Len, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Text_Value (Contracts.Text, Text (1 .. Len), Image, Built);
            end;

         when S.Record_Snap =>
            if Argument.Kind /= CCL.Host_Values.Text_Value then return; end if;
            declare
               OK      : Boolean;
               Cur     : Integer_64;
               Msg     : String (1 .. 256);
               Msg_Len : Natural := 0;
               Label   : constant String := Argument.Content.Data (1 .. Argument.Content.Length);
            begin
               CCL_Snapshots.Record_Snap (Label, OK, Cur, Msg, Msg_Len, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Switch_Value (Contracts.Switch, OK, Cur, Msg (1 .. Msg_Len), Image, Built);
            end;

         when S.Activate =>
            if Argument.Kind /= CCL.Host_Values.Object_Value then return; end if;
            declare
               Obj      : Views.Snapshot;
               Captured : Boolean;
            begin
               Views.Capture (Obj, Contracts.Activate, Argument.Object, Captured);
               if not Captured then return; end if;
               declare
                  Svc   : constant String := Views.Text (Obj, Views.Field (Obj, Views.Root (Obj), S.ACTIVATE_SERVICE));
                  Dig   : constant String := Views.Text (Obj, Views.Field (Obj, Views.Root (Obj), S.ACTIVATE_DIGEST));
                  Try_S : constant Integer_64 :=
                    CCL.Objects.Integer_Of
                      (Views.Scalar (Obj, Views.Field (Obj, Views.Root (Obj), S.ACTIVATE_TRY_SECONDS)));
                  Lbl   : constant String := Views.Text (Obj, Views.Field (Obj, Views.Root (Obj), S.ACTIVATE_LABEL));
                  OK    : Boolean;
                  Cur   : Integer_64;
                  Msg   : String (1 .. 256);
                  Msg_L : Natural := 0;
               begin
                  CCL_Snapshots.Activate (Svc, Dig, Try_S, Lbl, OK, Cur, Msg, Msg_L, Reply.Success, Why);
                  if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
                  S.Switch_Value (Contracts.Switch, OK, Cur, Msg (1 .. Msg_L), Image, Built);
               end;
            end;

         when S.Switch =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               OK    : Boolean;
               Cur   : Integer_64;
               Msg   : String (1 .. 256);
               Msg_L : Natural := 0;
            begin
               CCL_Snapshots.Switch (Argument.Integer, OK, Cur, Msg, Msg_L, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Switch_Value (Contracts.Switch, OK, Cur, Msg (1 .. Msg_L), Image, Built);
            end;

         when S.Confirm =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               OK    : Boolean;
               Cur   : Integer_64;
               Msg   : String (1 .. 256);
               Msg_L : Natural := 0;
            begin
               CCL_Snapshots.Confirm (OK, Cur, Msg, Msg_L, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Switch_Value (Contracts.Switch, OK, Cur, Msg (1 .. Msg_L), Image, Built);
            end;

         when S.Rollback =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               OK    : Boolean;
               Cur   : Integer_64;
               Msg   : String (1 .. 256);
               Msg_L : Natural := 0;
            begin
               CCL_Snapshots.Rollback (Argument.Integer, OK, Cur, Msg, Msg_L, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.Switch_Value (Contracts.Switch, OK, Cur, Msg (1 .. Msg_L), Image, Built);
            end;

         when S.GC =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            declare
               OK : Boolean;
               Rem_N, Kept_N : Integer_64;
            begin
               CCL_Snapshots.GC (Argument.Integer, OK, Rem_N, Kept_N, Reply.Success, Why);
               if not Reply.Success then Reply.Why := CCL.CuBit_Failures.To_CCL (Why); return; end if;
               S.GC_Value (Contracts.GC, OK, Rem_N, Kept_N, Image, Built);
            end;
      end case;

      Reply.Success := Built;
      if Built then
         Reply.Value := CCL.Host_Values.Object_Constant (Image);
      else
         Reply.Why := CCL.Failures.Failed
           (CCL.Failures.Exhausted, "snapshots: reply does not fit one CCL result");
      end if;
   end Invoke;

end CCL_Snapshot_Bindings;
