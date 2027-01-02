with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Authority;
with CCL.Objects;
with CCL_Authority;
with CuBit.Failures;

package body CCL_Authority_Bindings is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;

   package A renames CCL.Interfaces.Authority;

   Contracts : A.Contracts;

   function Handles (Binding : Unsigned_32) return Boolean is
     (for some Op in A.Operation => Binding = A.Binding_Of (Op));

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
      if not CCL_Authority.Available then
         return;
      end if;
      A.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then
         return;
      end if;

      CCL.Catalog.Resolve_Schema (Catalog, A.ZONE_KEY, Contracts.Zone);
      CCL.Catalog.Resolve_Schema (Catalog, A.ZONES_KEY, Contracts.Zones);
      CCL.Catalog.Resolve_Schema (Catalog, A.AUTHORITY_KEY, Contracts.Authority);
      Success :=
        CCL.Objects.Is_Bound (Contracts.Zone) and then
        CCL.Objects.Is_Bound (Contracts.Zones) and then
        CCL.Objects.Is_Bound (Contracts.Authority);

      for Op in A.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "authority." & A.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, A.Binding_Of (Op), Grant);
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
      Op    : A.Operation := A.Zones;
      Found : Boolean := False;
      Why   : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      for Candidate in A.Operation loop
         if Binding = A.Binding_Of (Candidate) then
            Op := Candidate;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         return;
      end if;

      case Op is
         when A.Zones =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               return;
            end if;
            declare
               Entries : A.Zone_Entry_Array (1 .. A.MAX_ZONES);
               Count   : Natural := 0;
            begin
               CCL_Authority.List_Zones (Entries, Count, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               A.Zones_Value
                 (Contracts.Zones,
                  Entries (1 .. Natural'Min (Count, A.MAX_ZONES)),
                  Image, Built);
            end;

         when A.Self =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               return;
            end if;
            declare
               Info : A.Authority_Record;
            begin
               CCL_Authority.Query_Self (Info, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               A.Authority_Value (Contracts.Authority, Info, Image, Built);
            end;

         when A.Of_Pid =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               return;
            end if;
            declare
               Info : A.Authority_Record;
            begin
               CCL_Authority.Query_Pid (Argument.Integer, Info, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               A.Authority_Value (Contracts.Authority, Info, Image, Built);
            end;

         when A.Zone_By_Name =>
            if Argument.Kind /= CCL.Host_Values.Text_Value then
               return;
            end if;
            declare
               Arg_S : constant String := Argument.Content.Data (1 .. Argument.Content.Length);
               Info  : A.Authority_Record;
            begin
               CCL_Authority.Query_Zone (Arg_S, Info, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               A.Authority_Value (Contracts.Authority, Info, Image, Built);
            end;

         when A.Create_Zone | A.Pause_Zone | A.Resume_Zone | A.Wipe_Zone | A.Export_CCL =>
            if Argument.Kind /= CCL.Host_Values.Text_Value then
               return;
            end if;
            declare
               Arg_S : constant String := Argument.Content.Data (1 .. Argument.Content.Length);
               Buf   : String (1 .. CCL.Host_Values.Maximum_Text_Length) := [others => ' '];
               Len   : Natural := 0;
               Txt   : CCL.Host_Values.Text;
               Fit   : Boolean := False;
            begin
               case Op is
                  when A.Create_Zone =>
                     CCL_Authority.Create_Zone (Arg_S, Buf, Len, Reply.Success, Why);
                  when A.Pause_Zone =>
                     CCL_Authority.Pause_Zone (Arg_S, Buf, Len, Reply.Success, Why);
                  when A.Resume_Zone =>
                     CCL_Authority.Resume_Zone (Arg_S, Buf, Len, Reply.Success, Why);
                  when A.Wipe_Zone =>
                     CCL_Authority.Wipe_Zone (Arg_S, Buf, Len, Reply.Success, Why);
                  when others =>
                     CCL_Authority.Export_CCL (Arg_S, Buf, Len, Reply.Success, Why);
               end case;
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               CCL.Host_Values.Copy_Text
                 (Buf (1 .. Natural'Min (Len, Buf'Last)), Txt, Fit);
               if Fit then
                  Reply := (Value => CCL.Host_Values.Text_Constant (Txt), Success => True, Why => <>);
               else
                  Reply :=
                    (Value   => CCL.Host_Values.Integer_Constant (0),
                     Success => False,
                     Why     => CCL.Failures.Failed
                       (CCL.Failures.Exhausted, "authority text result exceeded limit"));
               end if;
               return;
            end;
      end case;

      if Built then
         Reply := (Value => CCL.Host_Values.Object_Constant (Image), Success => True, Why => <>);
      else
         Reply :=
           (Value   => CCL.Host_Values.Integer_Constant (0),
            Success => False,
            Why     => CCL.Failures.Failed
              (CCL.Failures.Exhausted, "authority result exceeded CCL object capacity"));
      end if;
   end Invoke;

end CCL_Authority_Bindings;
