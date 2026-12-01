with CuBit.Handles.IPC;
with CuBit.Monotonic;
with CuBit.Waits;
with Intel_GPU_Wait_Report;
with Startup;

package body Intel_GPU_Supervisor is
   package IPC renames CuBit.Handles.IPC;
   use CuBit.Messages;
   use type IPC.Carried_Kind;

   function Endpoint return CuBit.Handles.Endpoint is (Startup.Device_Manager);

   function Stripped (Tag : MessageTag) return MessageTag is
     ((label    => Tag.label,
       length   => Tag.length,
       protocol => Tag.protocol,
       ipc      => No_IPC_Flags,
       reserved => Tag.reserved));

   function Extract_Region (Item : IPC.Carried) return CuBit.Handles.Device_Memory is
   begin
      if Item.Kind /= IPC.Present then
         return CuBit.Handles.No_Device_Memory;
      end if;
      declare
         Region : constant IPC.Accepted_Device_Memory := IPC.Accept_Device_Memory (Item);
      begin
         if Region.OK then
            return Region.Value;
         end if;
      end;
      declare
         Closed : constant IPC.Close_Result := IPC.Close (Item);
         pragma Unreferenced (Closed);
      begin
         null;
      end;
      return CuBit.Handles.No_Device_Memory;
   end Extract_Region;

   function Call_Once (Msg : in out Message; Deadline : Unsigned_64) return Boolean is
      Tag : constant MessageTag := capCall (Endpoint, Msg, Deadline);
   begin
      if Tag = NULL_TAG then
         return False;
      end if;
      Msg.tag := Stripped (Tag);
      return True;
   end Call_Once;

   function Call (Msg : in out Message; Timeout_Ms : Unsigned_64 := 30_000) return Boolean is
      Original : constant Message := Msg;
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Now, Limit : Unsigned_64;
      Tag : MessageTag;
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if Started = Unsigned_64'Last then
         return False;
      end if;
      Limit := (if Started > Unsigned_64'Last - Timeout_Ms then Unsigned_64'Last else Started + Timeout_Ms);
      loop
         Now := CuBit.Monotonic.Milliseconds;
         if Now = Unsigned_64'Last or else Now < Started or else Now >= Limit then
            return False;
         end if;
         Msg := Original;
         Tag := Stripped (capCall (Endpoint, Msg, Limit));
         if Tag = NULL_TAG then
            return False;
         end if;
         if Tag = (label => 16#F002#, length => 0, protocol => 0, ipc => <>, reserved => 0)
           and then Msg.words = [0, 0, 0, 0]
         then
            Intel_GPU_Wait_Report.Pulse (Intel_GPU_Wait_Report.Devmgr_Grant);
            Ignored := CuBit.Waits.Sleep_For (1);
         else
            Msg.tag := Tag;
            return True;
         end if;
      end loop;
   end Call;

   function Call_Region
     (Msg        : in out Message;
      Region     : out CuBit.Handles.Device_Memory;
      Timeout_Ms : Unsigned_64 := 30_000) return Boolean
   is
      Original : constant Message := Msg;
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Now, Limit : Unsigned_64;
      Tag : MessageTag;
      Item : IPC.Carried;
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Region := CuBit.Handles.No_Device_Memory;
      if Started = Unsigned_64'Last then
         return False;
      end if;
      Limit := (if Started > Unsigned_64'Last - Timeout_Ms then Unsigned_64'Last else Started + Timeout_Ms);
      loop
         Now := CuBit.Monotonic.Milliseconds;
         if Now = Unsigned_64'Last or else Now < Started or else Now >= Limit then
            return False;
         end if;
         Msg := Original;
         Tag := Stripped (IPC.Call_Accepting (Endpoint, Msg, Limit, Item));
         if Tag = NULL_TAG then
            if Item.Kind = IPC.Present then
               declare
                  Closed : constant IPC.Close_Result := IPC.Close (Item);
                  pragma Unreferenced (Closed);
               begin
                  null;
               end;
            end if;
            return False;
         end if;
         if Tag = (label => 16#F002#, length => 0, protocol => 0, ipc => <>, reserved => 0)
           and then Msg.words = [0, 0, 0, 0]
         then
            if Item.Kind = IPC.Present then
               declare
                  Closed : constant IPC.Close_Result := IPC.Close (Item);
                  pragma Unreferenced (Closed);
               begin
                  null;
               end;
            end if;
            Intel_GPU_Wait_Report.Pulse (Intel_GPU_Wait_Report.Devmgr_Grant);
            Ignored := CuBit.Waits.Sleep_For (1);
         else
            Msg.tag := Tag;
            Region := Extract_Region (Item);
            return True;
         end if;
      end loop;
   end Call_Region;
end Intel_GPU_Supervisor;
