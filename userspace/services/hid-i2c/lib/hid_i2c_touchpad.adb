pragma Ada_2022;
with Interfaces;
package body HID_I2C_Touchpad with SPARK_Mode is
   use type Interfaces.Unsigned_8, Interfaces.Unsigned_16;
   use type W.Word, Schema.Word, Schema.Count, Schema.Status;
   use type Schema.Report_Kind, Schema.Bit_Count, Schema.Numeric_Value;
   use type Names.Status, HID_I2C_Wire.Feature_Count;
   use type Bindings.Work_Count, Source.Configure_Status, Device.Phase, Device.Request_Result;
   use type Source.Coordinate_Policy;
   Touchpad_Usage : constant Schema.Word := 16#000D_0005#;
   Device_Config_Usage : constant Schema.Word := 16#000D_000E#;
   Input_Mode_Usage : constant Schema.Word := 16#000D_0052#;
   Surface_Switch_Usage : constant Schema.Word := 16#000D_0057#;
   Button_Switch_Usage : constant Schema.Word := 16#000D_0058#;
   Touchpad_Input_Mode : constant Interfaces.Unsigned_16 := 3;
   Application_Collection : constant Schema.Byte := 1;
   Constant_Flag : constant Schema.Word := 1;
   Variable_Flag : constant Schema.Word := 2;
   Core : Device.State;
   Signal : Source.State;
   Active_Settings : Configuration := (Source.Reports.Frames.Contact_Limit'First, 0,
      (0, 0), (0, 0), (1, 1), (1, 1), Source.Pointer.As_Reported,
      Source.Pointer.As_Reported, Source.Pointer.Require_Confident, [others => Source.Ignore], Source.Caller_Bounds);
   Current_Time : W.Word := W.Word'Last;
   Info : Admission_Report;
   Input_Info : Source.Report;
   Layout : Schema.Result;
   Fields : Schema.Field_Table (1 .. Maximum_Fields);
   Usages : Schema.Usage_Table (1 .. Maximum_Usages);
   Collections : Schema.Collection_Table (1 .. Maximum_Collections);

   procedure Set_Feature_Bits
     (Payload : in out HID_I2C_Wire.Feature_Payload;
      Offset  : Schema.Bit_Count;
      Width   : Schema.Bit_Count;
      Value   : Interfaces.Unsigned_16)
   is
      Bit_Index, Bit_In_Byte : Natural;
      Byte_Pos : Positive;
   begin
      if Width = 0 or else Width > 16 then
         return;
      end if;
      for B in Schema.Bit_Count range 0 .. Width - 1 loop
         if Offset <= Schema.Bit_Count'Last - B then
            Bit_Index := Natural (Offset + B);
            Byte_Pos := Bit_Index / 8 + 1;
            Bit_In_Byte := Bit_Index mod 8;
            if Byte_Pos <= Payload'Last then
               if (Interfaces.Shift_Right (Value, Natural (B)) and 1) /= 0 then
                  Payload (Byte_Pos) :=
                    Payload (Byte_Pos) or Interfaces.Shift_Left (Interfaces.Unsigned_8 (1), Bit_In_Byte);
               end if;
            end if;
         end if;
      end loop;
   end Set_Feature_Bits;

   --  Discover standard Windows Precision Touchpad (PTP) Feature reports:
   --  1) Input Mode (0x0D/0x52) -> 3 (Touchpad), required to switch PTP
   --     devices (such as ELAN) out of mouse compatibility mode;
   --  2) Selective Reporting (0x0D/0x57 Surface + 0x0D/0x58 Button) -> 1.
   procedure Discover_PTP_Features
     (Features      : out HID_I2C_Wire.Feature_List;
      Feature_Total : out HID_I2C_Wire.Feature_Count)
   is
      Input_Mode_Req : HID_I2C_Wire.Feature_Request := (others => <>);
      Selective_Req  : HID_I2C_Wire.Feature_Request := (others => <>);
      F : Schema.Field_Span;
      Cur : Schema.Count;
      In_Config : Boolean;
      Usage : Schema.Word;
      Name_Res : Names.Status;
      Report_Bits : Schema.Bit_Count;
      Report_Bytes : Natural;
   begin
      Features := [others => (others => <>)];
      Feature_Total := 0;
      if Layout.Outcome /= Schema.Decoded
        or else Natural (Layout.Fields_Required) > Fields'Length
        or else Natural (Layout.Collections_Required) > Collections'Length
      then
         return;
      end if;
      for N in 1 .. Natural (Layout.Fields_Required) loop
         F := Fields (N);
         if F.Kind = Schema.Feature
           and then (F.Flags and Constant_Flag) = 0
           and then (F.Flags and Variable_Flag) /= 0
           and then F.Size in 1 .. 16
           and then F.Elements in 1 .. 16
         then
            Cur := F.Collection_ID;
            In_Config := False;
            for Depth in 1 .. Maximum_Collection_Depth loop
               exit when Cur = 0 or else Cur > Layout.Collections_Required;
               if Collections (Natural (Cur)).Kind = Application_Collection
                 and then Collections (Natural (Cur)).Usage in Device_Config_Usage | Touchpad_Usage
               then
                  In_Config := True;
                  exit;
               end if;
               exit when Collections (Natural (Cur)).Parent >= Cur;
               Cur := Collections (Natural (Cur)).Parent;
            end loop;
            if In_Config then
               Report_Bits := Layout.Bits (Schema.Feature, F.ID);
               Report_Bytes := Natural ((Report_Bits + 7) / 8);
               if Report_Bytes in 1 .. HID_I2C_Wire.Feature_Payload_Max then
                  for Elem in Schema.Bit_Count range 0 .. F.Elements - 1 loop
                     Names.Resolve (Layout, F, Usages, Elem, Usage, Name_Res);
                     if Name_Res = Names.Resolved then
                        declare
                           Bit_Off : constant Schema.Bit_Count := F.Offset + Elem * F.Size;
                        begin
                           if Bit_Off <= Report_Bits - F.Size then
                              if Usage = Input_Mode_Usage
                                and then F.Size >= 2
                                and then F.Logical_Minimum <= 3
                                and then F.Logical_Maximum >= 3
                                and then (not Input_Mode_Req.Present
                                          or else Input_Mode_Req.Report_ID = D.Byte (F.ID))
                              then
                                 Input_Mode_Req.Present := True;
                                 Input_Mode_Req.Report_ID := D.Byte (F.ID);
                                 Input_Mode_Req.Length := Report_Bytes;
                                 Set_Feature_Bits (Input_Mode_Req.Payload, Bit_Off, F.Size, Touchpad_Input_Mode);
                              elsif Usage in Surface_Switch_Usage | Button_Switch_Usage
                                and then F.Logical_Minimum <= 1
                                and then F.Logical_Maximum >= 1
                                and then (not Selective_Req.Present
                                          or else Selective_Req.Report_ID = D.Byte (F.ID))
                              then
                                 Selective_Req.Present := True;
                                 Selective_Req.Report_ID := D.Byte (F.ID);
                                 Selective_Req.Length := Report_Bytes;
                                 Set_Feature_Bits (Selective_Req.Payload, Bit_Off, F.Size, 1);
                              end if;
                           end if;
                        end;
                     end if;
                  end loop;
               end if;
            end if;
         end if;
      end loop;
      if Input_Mode_Req.Present and then Selective_Req.Present
        and then Input_Mode_Req.Report_ID = Selective_Req.Report_ID
      then
         --  Both usages live in the same Feature Report ID: merge their bits
         --  into one SET_REPORT payload so neither zeroes the other.
         Input_Mode_Req.Length := Positive'Max (Input_Mode_Req.Length, Selective_Req.Length);
         for I in Input_Mode_Req.Payload'Range loop
            Input_Mode_Req.Payload (I) := Input_Mode_Req.Payload (I) or Selective_Req.Payload (I);
         end loop;
         Feature_Total := Feature_Total + 1;
         Features (Positive (Feature_Total)) := Input_Mode_Req;
      else
         if Input_Mode_Req.Present then
            Feature_Total := Feature_Total + 1;
            Features (Positive (Feature_Total)) := Input_Mode_Req;
         end if;
         if Selective_Req.Present then
            Feature_Total := Feature_Total + 1;
            Features (Positive (Feature_Total)) := Selective_Req;
         end if;
      end if;
   end Discover_PTP_Features;

   procedure Compile_Report (Descriptor : D.Descriptor; Data : D.Bytes;
      Features : out HID_I2C_Wire.Feature_List; Feature_Total : out HID_I2C_Wire.Feature_Count;
      Accepted : out Boolean) is
      Root : Schema.Count := 0;
   begin
      Features := [others => (others => <>)];
      Feature_Total := 0;
      Accepted := False; Info := (others => <>);
      if W.Word (Data'Length) /= W.Word (Descriptor.Report_Length) then Info.Outcome := Parser_Refused; return; end if;
      Observe_Report_Data (Data);
      Schema.Parse (Schema.Bytes (Data), Fields, Usages, Collections, Layout);
      Info.Parser := Layout.Outcome; Info.At_Byte := Layout.At_Byte;
      Info.Fields_Required := Layout.Fields_Required; Info.Usages_Required := Layout.Usages_Required;
      Info.Collections_Required := Layout.Collections_Required;
      if Layout.Outcome /= Schema.Decoded then Info.Outcome := Parser_Refused; return; end if;
      for N in 1 .. Natural (Layout.Collections_Required) loop
         if Info.Root_Charge = Active_Settings.Binding_Budget then Info.Outcome := Root_Budget_Exhausted; return; end if;
         Info.Root_Charge := Info.Root_Charge + 1;
         if Collections (N).Parent = 0 and then Collections (N).Kind = Application_Collection and then
            Collections (N).Usage = Touchpad_Usage then
            if Root /= 0 then Info.Outcome := Touchpad_Ambiguous; return; end if;
            Root := Schema.Count (N);
         end if;
      end loop;
      if Root = 0 then Info.Outcome := Touchpad_Missing; return; end if;
      Info.Touchpad := Root;
      Source.Configure (Signal, Layout, Fields, Usages, Collections, Root, Active_Settings.Contact_Limit,
         Active_Settings.Binding_Budget - Info.Root_Charge, Active_Settings.X_Range, Active_Settings.Y_Range,
         Active_Settings.X_Gain, Active_Settings.Y_Gain, Active_Settings.X_Direction, Active_Settings.Y_Direction,
         Active_Settings.Confidence, Active_Settings.Buttons, Current_Time, Info.Binding_Charge, Info.Binding,
         Active_Settings.Coordinates);
      if Info.Binding.Outcome /= Source.Source_Configured then Info.Outcome := Source_Refused; return; end if;
      Discover_PTP_Features (Features, Feature_Total);
      Info.Features_Configured := Feature_Total;
      Info.Outcome := Source_Configured; Accepted := True;
   end Compile_Report;
   procedure Deliver_Input (Data : D.Bytes) is
   begin Source.Feed (Signal, Schema.Bytes (Data), Current_Time, Input_Info); end Deliver_Input;
   procedure Input_Lost is
   begin Source.Reset (Signal, Current_Time, Input_Info); end Input_Lost;
   procedure Start (Sender : CuBit.Process_IDs.Process_ID; Descriptor_Register : D.Register_Number;
      Settings : Configuration; Deadline : W.Millisecond; Now : W.Word;
      Clock_Available : Boolean; Result : out Start_Result) is
      Policy : Source.Pointer.State;
      Decision : Source.Pointer.Decision;
      Requested : Device.Request_Result;
   begin
      Result := Busy; if Device.Observe (Core).At_Phase /= Device.Cold then return; end if;
      Result := Invalid_Budget; if Settings.Binding_Budget = 0 then return; end if;
      if Settings.Coordinates = Source.Caller_Bounds then
         Source.Pointer.Configure (Policy, Settings.X_Range, Settings.Y_Range, Settings.X_Gain,
            Settings.Y_Gain, Settings.X_Direction, Settings.Y_Direction, Settings.Confidence, Decision);
         Result := Invalid_Calibration; if not Source.Pointer.Ready (Policy) then return; end if;
      end if;
      Active_Settings := Settings; Current_Time := Now;
      Device.Start (Core, Sender, Descriptor_Register, Deadline, Now, Clock_Available, Requested);
      Result := (if Requested = Device.Accepted then Started else Device_Not_Ready);
   end Start;
   function Observe return Device.Report is (Device.Observe (Core));
   function Admission return Admission_Report is (Info);
   function Report_Layout return Schema.Result is (Layout);
   function Report_Collection (Index : Natural) return Schema.Collection is
     (if Layout.Outcome = Schema.Decoded and then Index > 0
        and then Index in Collections'Range
        and then Index <= Natural (Layout.Collections_Required)
      then Collections (Index) else (others => <>));
   function Input_Observation return Source.Report is (Input_Info);
   function Ready return Boolean is (Device.Ready (Core) and then Source.Ready (Signal));
   function Input_Ready return Boolean is (Source.Input_Ready (Signal));
   function Quiescent return Boolean is (Device.Quiescent (Core));
   function Count return Input_Pending.Count_Type is (Source.Count (Signal));
   function Head return Input_Pending.Item is (Source.Head (Signal));
   procedure Acknowledge is
   begin Source.Acknowledge (Signal); end Acknowledge;
   procedure Consumer_Changed (Now : W.Word) is
   begin Source.Consumer_Changed (Signal, Now, Input_Info); end Consumer_Changed;
   function Wake_Deadline (Now, Otherwise : W.Word) return W.Word is
     (Source.Wake_Deadline (Signal, Now, Device.Wake_Deadline (Core, Now, Otherwise)));
   procedure Step (Now : W.Word; Clock_Available : Boolean) is
   begin Current_Time := Now; Device.Step (Core, Now, Clock_Available); end Step;
   procedure Reset_Interrupt (Ticket : W.Word; Result : out Device.Interrupt_Result) is
   begin Device.Reset_Interrupt (Core, Ticket, Result); end Reset_Interrupt;
   procedure Request_Input (Deadline : W.Millisecond; Now : W.Word; Clock_Available : Boolean;
      Result : out Device.Request_Result) is
   begin
      Result := Device.Busy;
      if not Input_Ready then return; end if;
      Current_Time := Now;
      Device.Request_Input (Core, Deadline, Now, Clock_Available, Result);
   end Request_Input;
   procedure Request_Stop (Now : W.Word) is
   begin Current_Time := Now; Device.Request_Stop (Core); end Request_Stop;
   procedure Close (Result : out Bus.Close_Result) is
   begin Device.Close (Core, Result); end Close;
   package body GPIO_Input is
      use type Owner.Phase;
      State : Owner.State;
      procedure Start (Now : W.Word; Clock_Available : Boolean; Result : out Owner.Start_Result) is
      begin Current_Time := Now; Owner.Start (State, Core, Now, Clock_Available, Result); end Start;
      procedure Step (Now : W.Word; Clock_Available : Boolean) is
      begin Current_Time := Now; Owner.Step (State, Core, Now, Clock_Available); end Step;
      procedure Receive_Control (Token : W.Word; Sender : CuBit.Process_IDs.Process_ID;
         Delivery : Controls.Delivery_Status; Label : W.Operation; Protocol : W.Word;
         Words : GPIO_Control_Wire.Message_Words; Now : W.Word; Clock_Available : Boolean;
         Result : out Controls.Receive_Result) is
      begin
         Current_Time := Now;
         Owner.Receive_Control (State, Token, Sender, Delivery, Label, Protocol, Words, Now, Clock_Available, Result);
      end Receive_Control;
      procedure Receive_Event (Value : GPIO_Control_Wire.Event; Result : out Owner.Event_Result) is
      begin Owner.Receive_Event (State, Value, Result); end Receive_Event;
      function Observe return Owner.Report is (Owner.Observe (State));
      function Control_Token return W.Word is (Owner.Control_Token (State));
      function Wake_Deadline (Now, Otherwise : W.Word) return W.Word is
        (Owner.Wake_Deadline (State, Now, Device.Wake_Deadline (Core, Now, Otherwise)));
      function Ready return Boolean is
        (Observe.At_Phase in Owner.Armed | Owner.Reading | Owner.Acknowledging and then not Observe.Stopping and then
           Source.Ready (Signal) and then Device.Observe (Core).At_Phase in Device.Serving | Device.Read_Input);
      function Quiescent return Boolean is (Owner.Quiescent (State) and then Device.Quiescent (Core));
      procedure Request_Stop (Now : W.Word; Clock_Available : Boolean) is
      begin Current_Time := Now; Owner.Request_Stop (State, Core, Now, Clock_Available); end Request_Stop;
   end GPIO_Input;
end HID_I2C_Touchpad;
