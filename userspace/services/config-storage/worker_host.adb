with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Settings;
with CCL.Objects.Persistence;
with Config_Database;
with Config_Database.Schemas;
with Config_Schema_Protocol;
with Config_Worker_Protocol;
with Config_Worker_Storage;
with Config_Worker_Messages;
with Config_Worker_Receiver;
with Config_Worker_Startup;
with CuBit.Handles;
with CuBit.Handles.Services;
with Startup;

package body Worker_Host is
   package RT renames CuBit.Foundation.Runtime;

   --  The Config endpoint: the program's "config" startup entry. Its
   --  presence is not checked here: the generated Startup package's check
   --  stops the program before this library runs if the entry, or the
   --  whole startup table, is missing (CAP-003).
   function Config_Service return CuBit.Handles.Endpoint is (CuBit.Handles.Services.Config.Handle (Startup.Config));
   use type System.Address;

   Active_Database : System.Address := System.Null_Address;
   Recovery_Needed : Boolean := False;

   function Authorized (Sender : Process_ID; Tag : Unsigned_64) return Boolean is
      Owner : constant Process_ID := Registered_Driver (DRIVER_CONFIG);
   begin
      --  Kernel-stamped sender only. The held endpoint additionally
      --  pins grant ownership/lifetime in Acquire_Via_Capability.
      return Config_Worker_Startup.Authorized_Config_Request (Sender, Tag, Owner);
   end Authorized;

   procedure Invoke
     (Action : Config_Worker_Protocol.Operation; Name, Context : String;
      Expected_Revision : Config_Worker_Protocol.Number;
      Schema : CCL.Objects.Schema_Key; Input : CCL.Objects.Persistence.Packet;
      Output : out Config_Worker_Storage.Reply) is
   begin
      Config_Database.Invoke (Active_Database, Action, Name, Context, Expected_Revision,
                              Schema, Input, Output);
   end Invoke;

   procedure Invoke_Type
     (Action : Config_Schema_Protocol.Operation; Name, Context : String;
      Contract : CCL.Objects.Binding; Recovered : out CCL.Objects.Binding;
      Result : out Config_Schema_Protocol.Reply_Kind) is
   begin
      Config_Database.Schemas.Invoke
        (Active_Database, Action, Name, Context, Contract, Recovered, Result);
   end Invoke_Type;

   package Receiver is new Config_Worker_Receiver (Config_Service, Authorized, Invoke, Invoke_Type);
   Worker : Receiver.State;

   procedure Init_Worker (OK : out Boolean) is
   begin
      Recovery_Needed := False;
      OK := Active_Database /= System.Null_Address;
      if OK then
         debugPrint ("CONFIG-STORAGE: ready" & ASCII.LF);
      end if;
   end Init_Worker;

   procedure Handle_Worker_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      Response : Message;
      Saved    : CuBit.Handles.Reply;
      Kept     : Boolean;
   begin
      if not Authorized (From, Request.authorityTag) then
         RT.Send_Reply (From, Config_Worker_Messages.Error (Config_Worker_Messages.Denied));
         return;
      end if;

      --  FS/clock IPC may occur during database work: answer through the
      --  request's own saved reply, never the thread's current one.
      RT.Keep_Reply (Saved, Kept);
      if not Kept then
         --  No usable reply: do not borrow, stage, or write.
         RT.Send_Reply (From, Config_Worker_Messages.Error (Config_Worker_Messages.Unavailable));
         return;
      end if;

      Receiver.Handle (Worker, From, Request, Response);
      RT.Answer_Saved (Saved, Response);
      if Receiver.Needs_Recovery (Worker) then
         Recovery_Needed := True;
         Done := True;
      end if;
   end Handle_Worker_Request;

   procedure Quiesce_Worker is
   begin
      if RT.Stop_Requested and then not Recovery_Needed then
         debugPrint ("CONFIG-STORAGE: stop requested; closing cleanly" & ASCII.LF);
      end if;
   end Quiesce_Worker;

   package Worker_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Init                      => Init_Worker,
      Handle_Request            => Handle_Worker_Request,
      Quiesce                   => Quiesce_Worker);

   function Database_Path
     (Buffer : System.Address; Capacity : Unsigned_64;
      Length : access Unsigned_64) return Unsigned_32
   is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Cubit_Config_Storage_Database;
      --  The answers the Rust worker tells apart (src/lib.rs): a path, or none.
      Path_Read : constant := 16#F000#;
      No_Path : constant := 16#F001#;
   begin
      if Length = null then return No_Path; end if;
      Length.all := 0;
      if Buffer = System.Null_Address then
         return No_Path;
      end if;
      --  Read once from bootstrap Config, BEFORE opening the database. There
      --  is deliberately no path default and no lookup in our own database.
      declare
         Stored : constant Setting.Reading := Setting.Read;
      begin
         if Stored.Kind /= Present then
            debugPrint ("CONFIG-STORAGE: reading " & Setting.Setting_Key & ": " &
                        CuBit.Settings.Outcome'Image (Stored.Kind) & ASCII.LF);
            return No_Path;
         end if;
         if Unsigned_64 (Stored.Item.Length) > Capacity then
            debugPrint ("CONFIG-STORAGE: " & Setting.Setting_Key & " is longer than the worker's buffer" & ASCII.LF);
            return No_Path;
         end if;
         declare
            Output : String (1 .. Stored.Item.Length) with Import, Address => Buffer;
         begin
            Output := CuBit.Settings.Image (Stored.Item);
         end;
         Length.all := Unsigned_64 (Stored.Item.Length);
      end;
      return Path_Read;
   end Database_Path;

   function Run (Database : System.Address) return Unsigned_32 is
   begin
      if Database = System.Null_Address then
         return 16#F001#;
      end if;
      Active_Database := Database;
      Recovery_Needed := False;
      Worker_Service.Run;
      if Recovery_Needed or else Receiver.Needs_Recovery (Worker) then
         return 16#F004#;
      end if;
      return 0;
   end Run;
end Worker_Host;
