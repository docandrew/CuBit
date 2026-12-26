pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Notifications;
with CuBit.Power_Event_Exchange;

package Power_Workers is
   package PE renames CuBit.Power_Event_Exchange;

   --  Button watcher handoff to main thread.
   Button_Pressed_Flag : Boolean := False with Atomic;
   Button_Event_Count  : Unsigned_64 := 0 with Volatile;
   Button_Event_Source : Unsigned_64 := 0 with Volatile;
   Button_Retry_Flag   : Boolean := False with Atomic;
   Button_Retry_Count  : Unsigned_64 := 0 with Volatile;
   Button_Failed_Flag  : Boolean := False with Atomic;
   Button_Failed_Label : Unsigned_64 := 0 with Volatile;
   Button_Failed_Code  : Unsigned_64 := 0 with Volatile;
   Button_Status_Flag  : Boolean := False with Atomic;
   Button_Status_Value : PE.Watch_Status := PE.Pressed with Volatile;

   --  Stop worker handoff to main thread.
   Stop_Result_Pending : Boolean := False with Atomic;
   Stop_Result_Apps    : Boolean := True with Volatile;
   Stop_Result_OK      : Boolean := False with Volatile;
   Stop_Result_Msg     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE with Volatile;
   Stop_Result_Ending  : Unsigned_64 := 0 with Volatile;

   function Has_Pending_Events return Boolean;

   --  Acquire-ordered snapshot of a completed Stop_Worker call. Reads payload
   --  only after observing Stop_Result_Pending = True and a Read_Barrier.
   procedure Take_Stop_Result
     (Ready  : out Boolean;
      Apps   : out Boolean;
      OK     : out Boolean;
      Msg    : out CuBit.Messages.Message;
      Ending : out Unsigned_64);

   procedure Configure
     (Process_Manager : CuBit.Handles.Endpoint;
      Firmware        : CuBit.Handles.Endpoint;
      Wake_Main       : CuBit.Handles.Notifications.Waker);

   procedure Start_Button_Watch (Started : out Boolean);

   procedure Start_Stop
     (Request : CuBit.Messages.Message;
      Apps    : Boolean;
      Started : out Boolean);
end Power_Workers;
