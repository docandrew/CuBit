pragma Ada_2022;
with CuBit.Handles;
with CuBit.Launching;
with CuBit.Messages;
with Desktop_Endpoints;
with Desktop_Status_Machines;
package body Desktop_Status_Refresh is
   use Interfaces;
   use CuBit.Messages;
   package SM renames Desktop_Status_Machines;
   package Clocks renames CuBit.Clocks;
   package Audio renames CuBit.Audio_Control;
   use type SM.Clock_Action, SM.Audio_Action_Kind, SM.Outcome;
   Reply_OK : constant Unsigned_32 := 16#F000#;
   Reply_Words : constant := 4;
   Seconds_Per_Day : constant := 86_400;
   Maximum_Offset_Encoding : constant := 2 * Seconds_Per_Day;
   First_Year : constant := 1970;
   Last_Year : constant := 2399;
   Months : constant := 12;
   Days : constant := 31;
   Last_Hour : constant := 23;
   Last_Minute : constant := 59;
   Byte_Mask : constant := 255;
   pragma Compile_Time_Error
     (SM.Percent'First /= Audio.Percent'First or else SM.Percent'Last /= Audio.Percent'Last,
      "the audio machine's levels are the mixer's");

   Clock_Machine : SM.Clock_State := SM.Idle;
   Audio_Machine : SM.Audio_State;
   Clock_Value : Clocks.Snapshot;
   Audio_Value : Audio.State;
   Clock_Fresh, Audio_Fresh : Boolean := False;
   Replacement_Machine : SM.Switch_State;
   Replacement_Changed : Boolean := False;
   Replacement_Outcome : SM.Outcome := SM.Answered;

   function Replacement_Shown return Boolean is (SM.Shown (Replacement_Machine));

   function Envelope (Reply : Message) return Boolean is
     (Reply.tag.label = Reply_OK and then Reply.tag.length = Reply_Words
      and then Reply.tag.protocol = 0 and then Reply.tag.reserved = 0);

   function Decode_Clock (Reply : Message) return Boolean is
      Y : constant Unsigned_64 := Shift_Right (Reply.words (1), 40);
      M : constant Unsigned_64 := Shift_Right (Reply.words (1), 32) and Byte_Mask;
      D : constant Unsigned_64 := Shift_Right (Reply.words (1), 24) and Byte_Mask;
      H : constant Unsigned_64 := Shift_Right (Reply.words (1), 16) and Byte_Mask;
      N : constant Unsigned_64 := Shift_Right (Reply.words (1), 8) and Byte_Mask;
      S : constant Unsigned_64 := Reply.words (1) and Byte_Mask;
   begin
      if Envelope (Reply)
        and then Reply.words (2) <= Maximum_Offset_Encoding
        and then Reply.words (3) <= Clocks.Time_Quality'Enum_Rep (Clocks.Time_Quality'Last)
        and then Y in First_Year .. Last_Year and then M in 1 .. Months
        and then D in 1 .. Days and then H <= Last_Hour and then N <= Last_Minute and then S <= Last_Minute
      then
         Clock_Value :=
           (Reply.words (0), Natural (Y), Natural (M), Natural (D),
            Natural (H), Natural (N), Natural (S),
            Integer (Reply.words (2)) - Seconds_Per_Day,
            Clocks.Time_Quality'Enum_Val (Reply.words (3)));
         Clock_Fresh := True;
         return True;
      end if;
      return False;
   end Decode_Clock;

   function Decode_Audio (Reply : Message) return Boolean is
   begin
      if Envelope (Reply)
        and then Reply.words (0) <= Unsigned_64 (Audio.Percent'Last)
        and then Reply.words (1) <= 1 and then Reply.words (2) <= 1
        and then Audio.Valid_Output_Word (Reply.words (3))
      then
         Audio_Value :=
           (Level          => Audio.Percent (Reply.words (0)),
            Muted          => Reply.words (1) = 1,
            Available      => Reply.words (2) = 1,
            Active         => Audio.Active_Of (Reply.words (3)),
            Has_HDA        => Audio.Has_HDA_Of (Reply.words (3)),
            Has_USB        => Audio.Has_USB_Of (Reply.words (3)),
            Has_Bluetooth  => Audio.Has_Bluetooth_Of (Reply.words (3)),
            Capture_Active => Audio.Capture_Active_Of (Reply.words (3)));
         Audio_Fresh := True;
         return True;
      end if;
      return False;
   end Decode_Audio;

   function Call_Service (Service : CuBit.Handles.Endpoint; Msg : in out Message) return Boolean is
      Tag : MessageTag;
   begin
      if not CuBit.Handles.Valid (Service) then
         return False;
      end if;
      Tag := capCall (Service, Msg, Deadline_After (1_000));
      return Tag /= NULL_TAG;
   end Call_Service;

   procedure Request_Clock (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Msg : Message := NULL_MESSAGE;
      Act : SM.Clock_Action;
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      SM.Step (Clock_Machine, SM.Due, Act);
      if Act = SM.Submit_Read then
         Msg.tag.label := Clocks.Snapshot_Operation;
         if Call_Service (Desktop_Endpoints.Clock_Service, Msg) then
            Ignore := Decode_Clock (Msg);
         end if;
         SM.Step (Clock_Machine, SM.Done, Act);
      end if;
   end Request_Clock;

   procedure Perform_Audio (Initial : SM.Audio_Action) is
      Act : SM.Audio_Action := Initial;
      Msg : Message;
      Result : SM.Outcome;
   begin
      while Act.Kind /= SM.None loop
         Msg := NULL_MESSAGE;
         case Act.Kind is
            when SM.None =>
               exit;
            when SM.Submit_Get =>
               Msg.tag.label := Audio.Get_State;
            when SM.Submit_Set =>
               Msg.tag.label := Audio.Set_State;
               Msg.tag.length := 2;
               Msg.words (0) := Unsigned_64 (Act.Value.Level);
               Msg.words (1) := Boolean'Pos (Act.Value.Muted);
         end case;
         if not Call_Service (Desktop_Endpoints.Mixer_Control, Msg) then
            Result := SM.Not_Delivered;
         elsif Decode_Audio (Msg) then
            Result := SM.Answered;
         else
            Result := SM.Refused;
         end if;
         SM.Step (Audio_Machine, (Kind => SM.Done, Result => Result), Act);
      end loop;
   end Perform_Audio;

   procedure Request_Audio (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Act : SM.Audio_Action;
   begin
      SM.Step (Audio_Machine, (Kind => SM.Due), Act);
      Perform_Audio (Act);
   end Request_Audio;

   procedure Set_Audio (Level : Audio.Percent; Muted : Boolean;
                        Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Act : SM.Audio_Action;
   begin
      SM.Step (Audio_Machine, (Kind => SM.Set, Value => (Level, Muted)), Act);
      Perform_Audio (Act);
   end Set_Audio;

   procedure Set_Audio_Output (Target : Audio.Output_Device;
                               Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Msg : Message := NULL_MESSAGE;
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      Msg.tag.label := Audio.Set_Output;
      Msg.tag.length := 1;
      Msg.words (0) := Audio.Output_Device'Enum_Rep (Target);
      if Call_Service (Desktop_Endpoints.Mixer_Control, Msg) then
         Ignore := Decode_Audio (Msg);
      end if;
   end Set_Audio_Output;

   procedure Perform_Replacement (Initial : SM.Switch_Action) is
      Act : SM.Switch_Action := Initial;
      Msg : Message;
      Result : SM.Outcome;
   begin
      while Act.Submit loop
         Msg := CuBit.Launching.Set_Staged_Launches (Act.Value);
         if not Call_Service (Desktop_Endpoints.Process_Manager, Msg) then
            Result := SM.Not_Delivered;
         elsif CuBit.Launching.Staged_Launches_Set (Msg) then
            Result := SM.Answered;
         else
            Result := SM.Refused;
         end if;
         SM.Step (Replacement_Machine, (Kind => SM.Done, Result => Result), Act);
         Replacement_Changed := True;
         Replacement_Outcome := Result;
      end loop;
   end Perform_Replacement;

   procedure Set_Replacement (On : Boolean; Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Act : SM.Switch_Action;
   begin
      SM.Step (Replacement_Machine, (Kind => SM.Flip, Value => On), Act);
      Perform_Replacement (Act);
   end Set_Replacement;

   procedure Take_Replacement (Confirmed : out Boolean; Changed : out Boolean;
                               Answered : out Boolean) is
   begin
      Confirmed := Replacement_Machine.Confirmed;
      Answered := Replacement_Outcome = SM.Answered;
      Changed := Replacement_Changed;
      Replacement_Changed := False;
   end Take_Replacement;

   procedure Take_Clock (Value : out Clocks.Snapshot; Fresh : out Boolean) is
   begin
      Value := Clock_Value; Fresh := Clock_Fresh; Clock_Fresh := False;
   end Take_Clock;

   procedure Take_Audio (Value : out Audio.State; Fresh : out Boolean) is
   begin
      Value := Audio_Value; Fresh := Audio_Fresh; Audio_Fresh := False;
   end Take_Audio;
end Desktop_Status_Refresh;
