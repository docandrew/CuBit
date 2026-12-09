with CuBit.Console_Route;
with CuBit.Waits;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Desktop_Protocol;
with CuBit.Desktop_Messages;
with Native_GPU_Presentation;
with Native_GPU_Probe_Protocol;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.C_ABI;
with Startup;

-- Bootstrap diagnostic consumer, NOT an ANV device or a render client.
-- devmgr launches it with two startup endpoints, both badged
-- Native_GPU_Probe_Protocol.Viewer_Tag: "gpu-probe" (intel-gpu) and
-- "device-manager" (devmgr). It asks devmgr for Desktop's endpoint (the reply
-- carries it, CAP-002) before any pixel memory object is acquired.
procedure Main is
   package D renames CuBit.Desktop_Protocol;
   package MO renames CuBit.Handles.Memory_Objects;
   package HIPC renames CuBit.Handles.IPC;
   package P renames Native_GPU_Presentation;
   package Q renames Native_GPU_Probe_Protocol;
   use type D.Status_Code;
   use type D.Input_Event_Kind;
   use type D.Surface_Name;
   Driver : constant CuBit.Handles.Endpoint := Startup.Gpu_Probe;
   Desktop : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Label : constant Unsigned_32 := Q.Label;
   Root_Token : Unsigned_64 := 0;
   Root_Mem : MO.Memory := MO.No_Memory;
   Child : aliased Unsigned_64 := 0;
   Surface : D.Surface_Name := 0;
   Ignored : Unsigned_64;
   Status : Unsigned_32;
   After_Serial : Unsigned_64 := 0;
   --  Why Run ended: the exit code devmgr names in its log line.
   Outcome : Q.Viewer_Outcome := Q.Closed;
   use type Q.Viewer_Outcome;
   Binding_Bound : constant Unsigned_64 := 0;
   Binding_Not_Yet : constant Unsigned_64 := 2;
   Binding_Attempts : constant := 600;
   Binding_Retry_Ms : constant := 100;

   function To_Probe_Words (W : MessageWords) return Q.Words is
     ([W (0), W (1), W (2), W (3)]);

   function Send (Request : D.Wire_Message) return D.Wire_Message is
      Msg : Message := CuBit.Desktop_Messages.From_Wire (Request);
      Returned : MessageTag;
   begin
      Returned := capCall (Desktop, Msg, CuBit.Messages.Wait_Forever);
      if Returned /= Msg.tag then return (others => <>); end if;
      return CuBit.Desktop_Messages.To_Wire (Msg);
   end Send;

   procedure Probe (Retire : Boolean; Words : out MessageWords; Mem : out MO.Memory) is
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
      Carried : HIPC.Carried;
      Action : constant Q.Operation :=
        (if Retire then Q.Retire_Target else Q.Read_Target);
   begin
      Mem := MO.No_Memory;
      Msg.tag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := MessageWords (Q.Request (Action, (if Retire then Root_Token else 0)));
      if Retire then
         Returned := capCall (Driver, Msg, CuBit.Messages.Wait_Forever);
      else
         Returned := HIPC.Call_Accepting (Driver, Msg, CuBit.Messages.Wait_Forever, Carried);
      end if;
      if Returned.label /= Label or else Returned.length /= 4 or else
        Returned.protocol /= 0 or else Returned.reserved /= 0 or else
        Msg.tag /= Returned or else not Q.Valid_Reply (Action, To_Probe_Words (Msg.words))
      then
         if not Retire then
            declare
               Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Carried);
               pragma Unreferenced (Ignore_Close);
            begin null; end;
         end if;
         Words := [5, 1, 0, 0];
         return;
      end if;
      if not Retire then
         declare
            Accepted : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Carried);
            Ignore_Close : HIPC.Close_Result;
            pragma Unreferenced (Ignore_Close);
         begin
            if Accepted.OK then
               Mem := Accepted.Value;
            else
               Ignore_Close := HIPC.Close (Carried);
            end if;
         end;
      end if;
      Words := Msg.words;
   end Probe;

   procedure Cleanup is
      Result : MessageWords;
      Unused_Mem : MO.Memory;
      Closed : Boolean;
   begin
      if Surface /= 0 then
         declare
            Reply_Wire : constant D.Wire_Message := Send
              (D.Encode_Destroy ((Surface => Surface)));
            pragma Unreferenced (Reply_Wire);
         begin null; end;
      end if;
      if MO.Valid (Root_Mem) then
         Closed := MO.Close (Root_Mem);
         pragma Unreferenced (Closed);
         Root_Mem := MO.No_Memory;
      end if;
      if Child /= 0 then
         loop
            Status := P.Retire (Child);
            exit when Status = 0;
            Ignored := CuBit.Waits.Sleep_For (100);
         end loop;
         Child := 0;
      end if;
      if Root_Token /= 0 then
         loop
            Probe (True, Result, Unused_Mem);
            exit when Result (0) = 0;
            Ignored := CuBit.Waits.Sleep_For (100);
         end loop;
      end if;
   end Cleanup;

   procedure Run is
      Created : D.Creation_Result;
      Reply_Words : MessageWords;
      Closed : Boolean;
   begin
      declare
         Msg : Message;
         Returned : MessageTag;
         Carried : HIPC.Carried;
         Bound : Boolean := False;
      begin
         Outcome := Q.Binding_Timed_Out;
         for Attempt in 1 .. Binding_Attempts loop
            Msg := NULL_MESSAGE;
            Msg.tag := (label => Q.Desktop_Binding_Label, length => 4,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [1, 0, 0, 0];
            Returned := HIPC.Call_Accepting
              (Startup.Device_Manager, Msg, CuBit.Messages.Wait_Forever, Carried);
            if Returned.label /= Q.Desktop_Binding_Label or else
              Returned.length /= 4 or else Returned.reserved /= 0 or else
              not Q.Valid_Desktop_Reply (To_Probe_Words (Msg.words))
            then
               Outcome := Q.Binding_Malformed;
               exit;
            end if;
            if Msg.words (0) = Binding_Bound then
               declare
                  Accepted : constant HIPC.Accepted_Endpoint :=
                    HIPC.Accept_Endpoint (Carried);
               begin
                  if Accepted.OK then
                     Desktop := Accepted.Value;
                     Bound := True;
                  else
                     Outcome := Q.Binding_Malformed;
                  end if;
               end;
               exit;
            end if;
            if Msg.words (0) /= Binding_Not_Yet then
               Outcome := Q.Binding_Refused;
               exit;
            end if;
            Ignored := CuBit.Waits.Sleep_For (Binding_Retry_Ms);
         end loop;
         if not Bound then
            return;
         end if;
         Outcome := Q.Closed;
      end;
      if D.Decode_Hello_Result (Send (D.Encode_Hello (D.Current_Revision))).Status /= D.Success
      then Outcome := Q.Desktop_Unavailable; return; end if;
      Probe (False, Reply_Words, Root_Mem);
      if Reply_Words (0) /= 0 or else Reply_Words (3) /= 16384 or else
        Reply_Words (2) = 0 or else not MO.Valid (Root_Mem)
      then Outcome := Q.Target_Unavailable; return; end if;
      Root_Token := Reply_Words (2);
      Created := D.Decode_Creation_Result
        (Send (D.Encode_Create ((64, 64, D.Window_Surface, D.Desktop_Sized))));
      if Created.Status /= D.Success then Outcome := Q.Surface_Failed; return; end if;
      Surface := Created.Surface;
      Status := P.Forward (CuBit.Handles.C_ABI.To_C (Desktop), MO.Word_Of (Root_Mem), 0, 16384, Child'Access);
      if Status /= 0 then Outcome := Q.Forward_Failed; return; end if;
      Closed := MO.Close (Root_Mem);
      Root_Mem := MO.No_Memory;
      if not Closed then Outcome := Q.Return_Failed; return; end if;
      Status := P.Attach_Linear
        (CuBit.Handles.C_ABI.To_C (Desktop), Unsigned_64 (Surface), Child, 64, 64, 256);
      if Status /= 0 then Outcome := Q.Attach_Failed; return; end if;
      if D.Decode_Status (Send (D.Encode_Present ((Surface, (0, 0, 64, 64)))),
        D.Present_Surface) /= D.Success then Outcome := Q.Present_Failed; return; end if;
      debugPrint ("gpu-viewer: completed target attached; viewer copied no pixels" & ASCII.LF);
      loop
         declare
            Input : constant D.Input_Result := D.Decode_Input_Result
              (Send (D.Encode_Input_Request ((D.Poll_Input, Surface, After_Serial))), D.Poll_Input);
         begin
            exit when Input.Status /= D.Success;
            After_Serial := Input.Value.Serial;
            exit when Input.Value.Kind = D.Key_Pressed;
         end;
         Ignored := CuBit.Waits.Sleep_For (10);
      end loop;
   end Run;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Run;
   Cleanup;
   if Outcome /= Q.Closed then
      debugPrint ("gpu-viewer: ended: " & Q.Outcome_Name (Outcome) & ASCII.LF);
   end if;
   Ada.Command_Line.Set_Exit_Status
     (Ada.Command_Line.Exit_Status (Q.Viewer_Outcome'Enum_Rep (Outcome)));
end Main;
