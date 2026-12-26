pragma Ada_2022;
with CuBit.Barriers;
with CuBit.Handles.IPC;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.Waits;
with Power_Decisions;

package body Power_Workers is
   use CuBit.Messages;
   package PD renames Power_Decisions;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   use type PE.Watch_Status;
   use type N.ABI.Outcome;

   PM_Endpoint   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   ACPI_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Main_Waker    : N.Waker := N.No_Waker;
   Stop_Request  : Message := NULL_MESSAGE with Volatile;

   procedure Wake_Main is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if N.Valid (Main_Waker) then
         Ignore := N.Wake (Main_Waker);
      end if;
   end Wake_Main;

   procedure Configure
     (Process_Manager : CuBit.Handles.Endpoint;
      Firmware        : CuBit.Handles.Endpoint;
      Wake_Main       : N.Waker)
   is
   begin
      PM_Endpoint := Process_Manager;
      ACPI_Endpoint := Firmware;
      Main_Waker := Wake_Main;
   end Configure;

   procedure Button_Watcher (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Next_Id : Unsigned_64 := 1;
      Seen_Local : Unsigned_64 := 0;
      Retries : Unsigned_64 := 0;
      Msg : Message;
      Tag : MessageTag;
      Status : PE.Watch_Status;
      Again, Pressed : Boolean;
      Leaf : N.Waitable := N.No_Waitable;
      Waker : N.Waker := N.No_Waker;
      Call_Res : HIPC.Call_Result;
      Used_Waker : Boolean := False;
      Peer_Accepts_Waker : Boolean := True;
      Ignore : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore, Ignore_Close);
   begin
      if N.Create (N.Own_Process, Leaf) /= N.ABI.Ok then
         Leaf := N.No_Waitable;
      end if;
      loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => PE.Button_Watch, length => PE.Watch_Request_Words,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (PE.Request_Word) := Next_Id;
         Msg.words (PE.Seen_Word) := Seen_Local;
         Next_Id := Next_Id + 1;
         Used_Waker := False;
         if Peer_Accepts_Waker and then N.Valid (Leaf)
           and then N.Mint_Waker (Leaf, Badge => 1, Grant => False, Result => Waker) = N.ABI.Ok
         then
            Call_Res := HIPC.Call_With (ACPI_Endpoint, Msg, Wait_Forever,
                                        [1 => HIPC.Moved (Waker)], Capacity => 0);
            if not Call_Res.Sent_Taken then
               Ignore_Close := N.Close (Waker);
            end if;
            if Ending_Of (Call_Res.Tag) /= Call_Answered and then not Call_Res.Sent_Taken then
               Peer_Accepts_Waker := False;
               Msg := NULL_MESSAGE;
               Msg.tag := (label => PE.Button_Watch, length => PE.Watch_Request_Words,
                           protocol => 0, ipc => <>, reserved => 0);
               Msg.words (PE.Request_Word) := Next_Id - 1;
               Msg.words (PE.Seen_Word) := Seen_Local;
               Tag := capCall (ACPI_Endpoint, Msg, Wait_Forever);
            else
               Tag := Call_Res.Tag;
               Used_Waker := Call_Res.Sent_Taken;
            end if;
         else
            Tag := capCall (ACPI_Endpoint, Msg, Wait_Forever);
         end if;
         if Ending_Of (Tag) /= Call_Answered or else Msg.tag.label /= PE.Button_Watch
           or else not PE.Valid_Watch_Status (Msg.words (PE.Watch_Status_Word))
         then
            Button_Failed_Label := Unsigned_64 (Msg.tag.label);
            Button_Failed_Code := Unsigned_64 (Call_Ending'Enum_Rep (Ending_Of (Tag)));
            CuBit.Barriers.Write_Barrier;
            Button_Failed_Flag := True;
            Wake_Main;
            if N.Valid (Leaf) then
               Ignore_Close := N.Close (Leaf);
            end if;
            return;
         end if;
         Status := PE.To_Watch_Status (Msg.words (PE.Watch_Status_Word));
         if Used_Waker and then Status = PE.Superseded then
            Retries := 0;
            loop
               declare
                  Liveness_Us : constant Unsigned_64 := 5_000_000;
                  Now_Us      : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                  Limit_Us    : constant Unsigned_64 :=
                    (if Now_Us > Unsigned_64'Last - Liveness_Us then N.Forever
                     else Now_Us + Liveness_Us);
                  Bits        : constant Unsigned_64 := N.Wait (Leaf, Limit_Us);
               begin
                  exit when Bits /= 0;
                  if not HIPC.Describe (ACPI_Endpoint).Current then
                     Button_Failed_Label := Unsigned_64 (PE.Button_Watch);
                     Button_Failed_Code := Unsigned_64 (Call_Ending'Enum_Rep (Call_Ended));
                     CuBit.Barriers.Write_Barrier;
                     Button_Failed_Flag := True;
                     Wake_Main;
                     if N.Valid (Leaf) then
                        Ignore_Close := N.Close (Leaf);
                     end if;
                     return;
                  end if;
               end;
            end loop;
         elsif PD.Retry_Later (Status) then
            Retries := Retries + 1;
            Button_Retry_Count := Retries;
            CuBit.Barriers.Write_Barrier;
            Button_Retry_Flag := True;
            Wake_Main;
            Ignore := CuBit.Waits.Sleep_For (PE.Watch_Retry_Milliseconds);
         else
            Retries := 0;
            PD.After_Watch (Status, Msg.words (PE.Count_Word), Seen_Local, Again, Pressed);
            if Pressed then
               Button_Event_Count := Seen_Local;
               Button_Event_Source := Msg.words (PE.Source_Word);
               CuBit.Barriers.Write_Barrier;
               Button_Pressed_Flag := True;
               Wake_Main;
            elsif Status /= PE.Pressed then
               Button_Status_Value := Status;
               CuBit.Barriers.Write_Barrier;
               Button_Status_Flag := True;
               Wake_Main;
            end if;
            exit when not Again;
         end if;
      end loop;
      if N.Valid (Leaf) then
         Ignore_Close := N.Close (Leaf);
      end if;
   end Button_Watcher;

   procedure Stop_Worker (Argument : Unsigned_64) is
      Msg : Message := Stop_Request;
      Tag : MessageTag;
   begin
      Tag := capCall (PM_Endpoint, Msg, Wait_Forever);
      Stop_Result_Apps := Argument = 1;
      Stop_Result_OK := Ending_Of (Tag) = Call_Answered;
      Stop_Result_Msg := Msg;
      Stop_Result_Ending := Unsigned_64 (Call_Ending'Enum_Rep (Ending_Of (Tag)));
      CuBit.Barriers.Write_Barrier;
      Stop_Result_Pending := True;
      Wake_Main;
   end Stop_Worker;

   function Has_Pending_Events return Boolean is
     (Stop_Result_Pending
      or else Button_Pressed_Flag
      or else Button_Failed_Flag
      or else Button_Retry_Flag
      or else Button_Status_Flag);

   procedure Take_Stop_Result
     (Ready  : out Boolean;
      Apps   : out Boolean;
      OK     : out Boolean;
      Msg    : out CuBit.Messages.Message;
      Ending : out Unsigned_64)
   is
   begin
      Ready  := False;
      Apps   := False;
      OK     := False;
      Msg    := NULL_MESSAGE;
      Ending := 0;
      if not Stop_Result_Pending then
         return;
      end if;
      CuBit.Barriers.Read_Barrier;
      Apps   := Stop_Result_Apps;
      OK     := Stop_Result_OK;
      Msg    := Stop_Result_Msg;
      Ending := Stop_Result_Ending;
      CuBit.Barriers.Full_Barrier;
      Stop_Result_Pending := False;
      Ready  := True;
   end Take_Stop_Result;

   procedure Start_Button_Watch (Started : out Boolean) is
   begin
      CuBit.Threads.Start (Button_Watcher'Access, 0, Started);
   end Start_Button_Watch;

   procedure Start_Stop
     (Request : Message;
      Apps    : Boolean;
      Started : out Boolean)
   is
   begin
      Stop_Request := Request;
      CuBit.Barriers.Write_Barrier;
      CuBit.Threads.Start (Stop_Worker'Access, (if Apps then 1 else 2), Started);
   end Start_Stop;
end Power_Workers;
