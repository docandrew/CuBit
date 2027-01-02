with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Power;
with CCL.Objects;
with CCL_Power;
with CuBit.Failures;
with CuBit.Power_Sources;

package body CCL_Power_Bindings is
   use type Interfaces.Unsigned_32;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   package P renames CCL.Interfaces.Power;
   Sources_Contract : CCL.Objects.Binding;
   CPU_Contract     : CCL.Objects.Binding;
   Status_Contract  : CCL.Objects.Binding;

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean is
     (for some Op in P.Operation => Binding = P.Binding_Of (Op));

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants : in out CCL.Catalog.Granted_Bindings; Success : out Boolean)
   is
      Error : CCL.Catalog.Catalog_Error;
      Grant : CCL.Catalog.Grant_Result;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found : Boolean;
   begin
      Success := True;
      if not CCL_Power.Available then return; end if;
      P.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;
      CCL.Catalog.Resolve_Schema (Catalog, P.SOURCES_KEY, Sources_Contract);
      CCL.Catalog.Resolve_Schema (Catalog, P.CPU_KEY, CPU_Contract);
      CCL.Catalog.Resolve_Schema (Catalog, P.STATUS_KEY, Status_Contract);
      Success := CCL.Objects.Is_Bound (Sources_Contract)
        and then CCL.Objects.Is_Bound (CPU_Contract)
        and then CCL.Objects.Is_Bound (Status_Contract);
      for Op in P.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "power." & P.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, P.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   procedure Parse_Profile_Arg
     (Text : String; Profile : out P.CPU_Profile; Valid : out Boolean)
   is
   begin
      Profile := P.Balanced;
      Valid := True;
      if Text = "efficiency" or else Text = "Efficiency" or else Text = "EFFICIENCY" then
         Profile := P.Efficiency;
      elsif Text = "balanced" or else Text = "Balanced" or else Text = "BALANCED" then
         Profile := P.Balanced;
      elsif Text = "performance" or else Text = "Performance" or else Text = "PERFORMANCE" then
         Profile := P.Performance;
      else
         Valid := False;
      end if;
   end Parse_Profile_Arg;

   procedure Invoke
     (Binding : Interfaces.Unsigned_32; Argument : CCL.Host_Values.Value;
      Reply : out CCL.Host_Values.Call_Result)
   is
      Image : CCL.Objects.Image;
      Built : Boolean;
      Why   : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      if Binding = P.Binding_Of (P.Sources) then
         declare
            Sources : CuBit.Power_Sources.Source_Array;
            Count : CuBit.Power_Sources.Source_Count;
         begin
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            CCL_Power.Read (Sources, Count, Reply.Success, Why);
            if not Reply.Success then
               Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               return;
            end if;
            if Count > P.MAXIMUM_LISTED then
               Reply.Success := False;
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Exhausted, "power:" & Natural'Image (Count) & " sources do not fit one result");
               return;
            end if;
            P.Sources_Value (Sources_Contract, Sources, Count, Image, Built);
            Reply.Success := Built;
            if Built then
               Reply.Value := CCL.Host_Values.Object_Constant (Image);
            else
               Reply.Why := CCL.Failures.Failed (CCL.Failures.Exhausted, "power: the sources do not fit one result");
            end if;
         end;
      elsif Binding = P.Binding_Of (P.CPU) then
         declare
            Info : P.CPU_Performance;
         begin
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            CCL_Power.Read_CPU (Info, Reply.Success, Why);
            if not Reply.Success then
               Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               return;
            end if;
            P.CPU_Value (CPU_Contract, Info, Image, Built);
            Reply.Success := Built;
            if Built then
               Reply.Value := CCL.Host_Values.Object_Constant (Image);
            else
               Reply.Why := CCL.Failures.Failed (CCL.Failures.Exhausted, "power: CPU status did not encode");
            end if;
         end;
      elsif Binding = P.Binding_Of (P.Set_Profile) then
         declare
            Text : constant String :=
              (if Argument.Kind = CCL.Host_Values.Text_Value
               then Argument.Content.Data (1 .. Argument.Content.Length) else "");
            Profile : P.CPU_Profile;
            Valid   : Boolean;
            Status  : P.Profile_Status;
         begin
            if Argument.Kind /= CCL.Host_Values.Text_Value then return; end if;
            Parse_Profile_Arg (Text, Profile, Valid);
            if not Valid then
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Invalid_Argument,
                  "power: expected ""efficiency"", ""balanced"", or ""performance""");
               return;
            end if;
            CCL_Power.Set_CPU_Profile (Profile, Status, Reply.Success, Why);
            if not Reply.Success then
               Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               return;
            end if;
            P.Status_Value (Status_Contract, Status, Image, Built);
            Reply.Success := Built;
            if Built then
               Reply.Value := CCL.Host_Values.Object_Constant (Image);
            else
               Reply.Why := CCL.Failures.Failed (CCL.Failures.Exhausted, "power: status did not encode");
            end if;
         end;
      end if;
   end Invoke;
end CCL_Power_Bindings;
