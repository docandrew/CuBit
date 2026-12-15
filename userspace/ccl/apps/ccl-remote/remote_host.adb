with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Protocols;
with CuBit.Failures;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Console_Prelude;
with CCL.Host_Values;
with CCL.Interactive;
with CCL.Interfaces.Clock;
with CCL.Interfaces.Logs;
with CCL.Held_Texts;
with CCL.Language;
with CCL.Reactive_Session;
with CCL.Sessions;
with CCL_Authority_Bindings;
with CCL_Config_Bindings;
with CCL_File_Bindings;
with CCL_Image_Bindings;
with CCL_Log_Bindings;
with CCL_Metric_Bindings;
with CCL_Native_Bindings;
with CCL_Process_Bindings;
with Remote_Capture;
with Remote_Display_Bindings;

package body Remote_Host is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.Language.Interpretation_Status;

   CLOCK_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Host_Clock);
   SET_MINIMUM_BINDING : constant Unsigned_32 :=
     CCL.Binding_Blocks.First (CCL.Binding_Blocks.Log) +
     CCL.Interfaces.Logs.Operation'Pos (CCL.Interfaces.Logs.Set_Minimum);
   REPLY_OK : constant Unsigned_32 := 16#F000#;

   Catalog : CCL.Catalog.Interface_Catalog;
   Grants : CCL.Catalog.Granted_Bindings;
   Session : CCL.Sessions.Session;
   Ready : Boolean := False;
   Has_Here : Boolean := False;
   --  (display.capture): only with the display-capture grant.
   Display_Ready : Boolean := False;
   --  Per-request mTLS Consent Card gates for CCL bindings.
   Session_Allow_Files   : Boolean := True;
   Session_Allow_Capture : Boolean := True;
   --  The last evaluation's result text, whole (Read_Result reads it),
   --  plus its CCL.Sessions reactive cell metadata.
   Last_Result : CCL.Held_Texts.Text;
   Last_Cell   : Natural := 0;
   Last_Watch  : CCL.Sessions.Watch_Kind := CCL.Sessions.No_Watch;
   Last_Eff    : Boolean := False;
   Last_Deps   : CCL.Sessions.Cell_Dep_Array := [others => 1];
   Last_DCount : CCL.Sessions.Cell_Dep_Count := 0;

   procedure Set_Session_Grants (Allow_Files : Boolean; Allow_Capture : Boolean) is
   begin
      Session_Allow_Files := Allow_Files;
      Session_Allow_Capture := Allow_Capture;
   end Set_Session_Grants;

   procedure Read_Clock (Available : out Boolean; Value : out Unsigned_64) is
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Request.tag := (label => CuBit.Protocols.CLOCK_OP_MONOTONIC_MS,
                      length => 1, protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (CCL_Native_Bindings.Clock, Request, CuBit.Messages.Wait_Forever);
      Available := Tag.label = REPLY_OK and Tag.length = 1;
      Value := (if Available then Request.words (0) else 0);
   end Read_Clock;

   type Context_Type is null record;
   Context : Context_Type;

   procedure Invoke
     (Context : in out Context_Type; Binding : Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Context);
      Milliseconds : Unsigned_64;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      if Binding = SET_MINIMUM_BINDING then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Outside_Scope,
            "a remote session diagnoses: it does not change what logstore keeps",
            "change the minimum on the device (the Logs app's Keep box)");
      elsif CCL_Log_Bindings.Handles (Binding) then
         CCL_Log_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_Metric_Bindings.Handles (Binding) then
         CCL_Metric_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_Process_Bindings.Handles (Binding) then
         CCL_Process_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_Authority_Bindings.Handles (Binding) then
         CCL_Authority_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_Config_Bindings.Handles (Binding) then
         CCL_Config_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_File_Bindings.Handles (Binding) then
         if Session_Allow_Files then
            CCL_File_Bindings.Invoke (Binding, Argument, Reply);
         else
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Outside_Scope,
               "workspace file access is unchecked on the Desktop Agent Consent Card",
               "re-approve with Build & test enabled");
         end if;
      elsif CCL_Image_Bindings.Handles (Binding) then
         CCL_Image_Bindings.Invoke (Binding, Argument, Reply);
      elsif Display_Ready and then Remote_Display_Bindings.Handles (Binding) then
         if Session_Allow_Capture then
            Remote_Display_Bindings.Invoke (Binding, Argument, Reply);
         else
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Outside_Scope,
               "screen capture is unchecked on the Desktop Agent Consent Card",
               "re-approve with Capture screenshots enabled");
         end if;
      elsif Binding = CLOCK_BINDING
        and then Argument.Kind = CCL.Host_Values.Integer_Value and then Argument.Integer = 0
      then
         Read_Clock (Reply.Success, Milliseconds);
         if Reply.Success and then Milliseconds <= Unsigned_64 (Integer_64'Last) then
            Reply.Value := CCL.Host_Values.Integer_Constant (Integer_64 (Milliseconds));
         else
            Reply.Success := False;
         end if;
      end if;
   end Invoke;

   procedure Submit is new CCL.Sessions.Submit_With_Values (Context_Type, Invoke);
   procedure Reevaluate is new CCL.Sessions.Reevaluate_With_Values (Context_Type, Invoke);

   procedure Capture_Cell_Meta (Index : CCL.Sessions.History_Count) is
      Sub   : CCL.Sessions.Submission;
      Found : Boolean := False;
   begin
      Last_Cell := 0;
      Last_Watch := CCL.Sessions.No_Watch;
      Last_Eff := False;
      Last_DCount := 0;
      if Index = 0 then
         return;
      end if;
      CCL.Sessions.Recall (Session, Index, Sub, Found);
      if Found then
         Last_Cell := Sub.Cell_ID;
         Last_Watch := Sub.Watch;
         Last_Eff := Sub.Effectful;
         Last_DCount := Sub.Dep_Count;
         Last_Deps := Sub.Deps;
      end if;
   end Capture_Cell_Meta;

   procedure Initialize (Success : out Boolean) is
      Error : CCL.Catalog.Catalog_Error;
      Grant : CCL.Catalog.Grant_Result;
      Operation : CCL.Catalog.Resolved_Operation;
      Found, Available : Boolean;
      Sample : Unsigned_64;
   begin
      Ready := False;
      CCL.Catalog.Initialize (Catalog);
      CCL.Catalog.Initialize (Grants);
      CCL_Config_Bindings.Install (Catalog, Grants, Success);
      if Success then CCL_Log_Bindings.Install (Catalog, Grants, Success); end if;
      --  metrics.* (MET-002): read only, within the manifest's metrics scope.
      if Success then CCL_Metric_Bindings.Install (Catalog, Grants, Success); end if;
      if Success then CCL_Process_Bindings.Install (Catalog, Grants, Success); end if;
      if Success then CCL_Authority_Bindings.Install (Catalog, Grants, Success); end if;
      if Success then CCL_File_Bindings.Install (Catalog, Grants, Success); end if;
      if Success then CCL_Image_Bindings.Install (Catalog, Grants, Success); end if;
      if not Success then return; end if;
      --  Screenshots, when granted. A catalog that cannot take the display
      --  interface leaves the session without it, not without CCL.
      if Remote_Capture.Available then
         Remote_Display_Bindings.Install (Catalog, Grants, Display_Ready);
         if not Display_Ready then
            debugPrint ("ccl-remote: the display interface was not published; (display.capture) unavailable" &
                        ASCII.LF);
         end if;
      end if;
      CCL.Interfaces.Clock.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;
      CCL.Interfaces.Clock.Resolve_Monotonic_Ms (Catalog, Operation, Found);
      Success := Found;
      if not Success then return; end if;
      --  Grant the clock only after the granted endpoint answered once.
      Read_Clock (Available, Sample);
      if Available then
         CCL.Catalog.Install (Grants, Operation, CLOCK_BINDING, Grant);
         Success := Grant = CCL.Catalog.Grant_Added;
         if not Success then return; end if;
      end if;
      CCL.Sessions.Initialize (Session, Catalog);
      Has_Here := False;
      Ready := True;
   end Initialize;

   procedure Evaluate (Source : String; Succeeded : out Boolean) is
      Outcome : CCL.Language.Interpretation_Result;
   begin
      if not Ready then
         Succeeded := False;
         Last_Result := CCL.Held_Texts.To_Text ("the remote session's CCL environment did not start");
         return;
      end if;
      if CCL.Reactive_Session.Is_Prelude_Help_Command (Source) then
         Succeeded := True;
         Capture_Cell_Meta (0);
         Last_Result := CCL.Held_Texts.To_Text (CCL.Console_Prelude.Summary);
         return;
      end if;
      declare
         Lowered : constant String := CCL.Interactive.Lower (Source, Has_Here => Has_Here);
      begin
         Submit (Session, Lowered, CCL.Sessions.Default_Fuel, Grants, Context, Outcome);
         Succeeded := Outcome.Status = CCL.Language.Succeeded;
         if Succeeded and then Lowered'Length >= 12
           and then Lowered (Lowered'First .. Lowered'First + 11) = "(define here"
         then
            Has_Here := True;
         end if;
         Capture_Cell_Meta (CCL.Sessions.Length (Session));
         Last_Result := CCL.Held_Texts.To_Text (CCL.Sessions.Result_Image (Outcome));
      end;
   end Evaluate;

   procedure Reevaluate_Cell
     (Cell_ID   : Positive;
      Succeeded : out Boolean;
      Changed   : out Boolean)
   is
      Idx      : constant CCL.Sessions.History_Count :=
        (if Ready then CCL.Sessions.Index_Of_Cell (Session, Cell_ID) else 0);
      Old_Sub  : CCL.Sessions.Submission;
      Found    : Boolean := False;
      Outcome  : CCL.Language.Interpretation_Result;
      Reevaled : Boolean := False;
   begin
      Succeeded := False;
      Changed := False;
      if not Ready or else Idx = 0 then
         Capture_Cell_Meta (0);
         Last_Result := CCL.Held_Texts.To_Text ("cell %" & Positive'Image (Cell_ID) & " is no longer in session history");
         return;
      end if;
      CCL.Sessions.Recall (Session, Idx, Old_Sub, Found);
      Reevaluate (Session, Idx, CCL.Sessions.Default_Fuel, Grants, Context, Outcome, Reevaled);
      if not Reevaled then
         Capture_Cell_Meta (Idx);
         Last_Result := CCL.Held_Texts.To_Text ("cell cannot be re-evaluated");
         return;
      end if;
      Succeeded := Outcome.Status = CCL.Language.Succeeded;
      Changed := (not Found) or else not CCL.Sessions.Same_Outcome_Value (Old_Sub.Outcome, Outcome);
      Capture_Cell_Meta (Idx);
      Last_Result := CCL.Held_Texts.To_Text (CCL.Sessions.Result_Image (Outcome));
   end Reevaluate_Cell;

   function Last_Cell_ID return Natural is (Last_Cell);

   function Last_Watch_Kind return String is (CCL.Reactive_Session.Watch_Name (Last_Watch));

   function Last_Effectful return Boolean is (Last_Eff);
   function Last_Dep_Count return Natural is (Last_DCount);
   function Last_Dep (Index : Positive) return Positive is
     (if Index <= Last_DCount then Last_Deps (Index) else 1);

   function Result_Length return Natural is (CCL.Held_Texts.Length (Last_Result));

   function Result_Part (Offset, Count : Natural) return String is
     (if Offset >= Result_Length or else Count = 0 then ""
      else CCL.Held_Texts.Slice (Last_Result, Offset + 1, Offset + Natural'Min (Count, Result_Length - Offset)));
end Remote_Host;
