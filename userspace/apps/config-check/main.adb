with CuBit.Console_Route;
with CuBit.Process_Calls;
with CCL.Evaluation;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Config_Inspection;
with CuBit.Settings.Inspection;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with CuBit.Config_Protocol;
with Config_Worker_Startup;
with Startup;
with CCL.Catalog;
with CCL.Language;
with CCL.Host_Values;
with CCL.Sessions;
with CCL_Config_Bindings;

procedure Main is
   use CuBit.Config_Inspection;
   use type CuBit.Settings.Outcome;
   use type CuBit.Settings.Change_Outcome;
   package Settings renames CuBit.Settings;
   Config : constant Settings.Inspection.Inspector := Startup.Settings.Inspector;
   --  The raw protocol cases below call Config's endpoint directly.
   Service : constant CuBit.Handles.Endpoint := CuBit.Handles.Services.Config.Handle (Startup.Config);
   Value : Text;
   Result : Status;
   Write_Status : Settings.Change_Outcome;
   Stored : Settings.Text;
   Read_Status : Settings.Outcome;
   procedure Query (Op : Operation; Key : String; Value : out Text; Result : out Status;
                    In_Context : Context_ID := Machine_Context) is
   begin
      Settings.Inspection.Inspect (Config, Op, Key, In_Context, Value, Result);
   end Query;
   procedure Write (Key, Item : String; Result : out Settings.Change_Outcome) is
   begin
      Settings.Inspection.Write (Config, Key, Item, Result);
   end Write;
   Fixture : constant String := "inspector-native-ok";
   Max_Value_Fixture : constant String (1 .. 4096) := [others => 'x'];
   Msg : Message := NULL_MESSAGE;
   Reply_Msg : Message := NULL_MESSAGE;
   Loan_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Small_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Created, Sent : Boolean;
   Catalog : CCL.Catalog.Interface_Catalog;
   Grants : CCL.Catalog.Granted_Bindings;
   Installed : Boolean;
   Outcome : CCL.Language.Interpretation_Result;
   type Context is null record;
   Host : Context;
   procedure Invoke
     (State : in out Context; Binding : Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result) is
      pragma Unreferenced (State);
   begin
      CCL_Config_Bindings.Invoke (Binding, Argument, Reply);
   end Invoke;
   procedure Evaluate is new CCL.Evaluation.Evaluate_With_Values (Context, Invoke);
   procedure Check (Condition : Boolean; Name : String) is
   begin
      if not Condition then
         debugPrint ("TEST: FAIL config-inspection " & Name & ASCII.LF);
         CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
      end if;
   end Check;
   procedure Check_Data_Protocol is
      use CuBit.Config_Protocol;
      Full_Value : constant String (1 .. Maximum_Value) := [others => 'v'];
      Listed : Natural := 0;
      procedure Count (Key : String) is
         pragma Unreferenced (Key);
      begin
         Listed := Listed + 1;
      end Count;
      procedure List is new Settings.Inspection.For_Each (Count);
      Prefix : constant String := "test.config.";
      Key : constant String := Prefix & String'(1 .. 128 - Prefix'Length => 'k');
   begin
      Msg := NULL_MESSAGE;
      Msg.tag := (label => Config_Worker_Startup.Operation'Enum_Rep
        (Config_Worker_Startup.Attach_Worker), length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Own_Process_Word;
      Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
      Check (Msg.tag.label = 16#F007#, "client cannot nominate storage backend");
      debugPrint ("TEST: PASS config-backend-nomination-denied" & ASCII.LF);
      Query (Read_Value, "config.store", Value, Result);
      Check (Result = Missing, "no hidden backing path");
      Query (Read_Value, "clock.time-zone", Value, Result);
      Check (Result = OK and then Value.Data (1 .. Value.Length) = "UTC", "CCL seed wins over old disk overlay");
      for Label in Unsigned_32 range 16#0604# .. 16#0605# loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0);
         Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
         Check (Msg.tag.label = 16#F001#, "retired persistence opcode");
      end loop;
      Write (Key, Full_Value, Write_Status);
      Check (Write_Status = Settings.Done, "full 128-byte key plus 4096-byte value");
      Settings.Inspection.Read (Config, Key, Stored, Read_Status);
      Check (Read_Status = Settings.Present and Stored.Length = Full_Value'Length, "full value read size");
      Check (Settings.Image (Stored) = Full_Value, "full value bytes");
      Settings.Inspection.Delete (Config, Key, Write_Status);
      Check (Write_Status = Settings.Done, "native delete");
      Settings.Inspection.Read (Config, Key, Stored, Read_Status);
      Check (Read_Status = Settings.Absent, "native missing result");
      Write (Key, Full_Value & 'v', Write_Status);
      Check (Write_Status = Settings.Too_Long, "oversized client value rejected before copy");
      Write (Key, "", Write_Status);
      Check (Write_Status = Settings.Done, "empty value");
      Settings.Inspection.Read (Config, Key, Stored, Read_Status);
      Check (Read_Status = Settings.Present and Stored.Length = 0, "empty value distinct from missing");
      Settings.Inspection.Delete (Config, Key, Write_Status);
      List (Config, "test.config", Read_Status);
      Check (Read_Status = Settings.Present and Listed = 0, "empty native listing");
      for I in 0 .. 39 loop
         declare
            List_Key : constant String := "test.config.bulk." &
              Character'Val (Character'Pos ('A') + I) &
              String'(1 .. 110 => 'k');
         begin
            Write (List_Key, "", Write_Status);
            Check (Write_Status = Settings.Done, "full native listing fixture");
         end;
      end loop;
      List (Config, "test.config.bulk", Read_Status);
      Check (Read_Status = Settings.Unavailable and Listed = 0,
             "native listing rejects overflow without partial publication");
      for I in 0 .. 39 loop
         declare
            List_Key : constant String := "test.config.bulk." &
              Character'Val (Character'Pos ('A') + I) &
              String'(1 .. 110 => 'k');
         begin
            Settings.Inspection.Delete (Config, List_Key, Write_Status);
            Check (Write_Status = Settings.Done, "native listing cleanup");
         end;
      end loop;
      CuBit.Memory_Loans.Create_Mapped (2, Loan_Buf, Created);
      Check (Created, "data malformed fixture");
      declare
         Shared : String (1 .. 17) with Import, Address => Loan_Buf.Base;
      begin
         Shared := "test.config.value";
      end;
      for Op in CuBit.Config_Protocol.Operation loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => CuBit.Config_Protocol.Operation'Enum_Rep (Op), length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64'Last, 0];
         CuBit.Memory_Loans.Call_Lending
           (Service, Loan_Buf, Writable => True, Request => Msg, Reply => Reply_Msg, OK => Sent);
         Check (Sent and then Reply_Msg.tag.label = 16#F001#, "oversized wire key");
         Msg.tag := (label => CuBit.Config_Protocol.Operation'Enum_Rep (Op), length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, 17, 0];
         Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
         Check (Msg.tag.label = 16#F001#, "missing memory handle rejected");
         Msg.tag := (label => CuBit.Config_Protocol.Operation'Enum_Rep (Op), length => 2,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 17, 0, 0];
         Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
         Check (Msg.tag.label = 16#F001#, "legacy raw-slot frame rejected");
      end loop;
      CuBit.Memory_Loans.Create_Mapped (1, Small_Buf, Created);
      Check (Created, "short mapping fixture");
      Msg := NULL_MESSAGE;
      Msg.tag := (label => CuBit.Config_Protocol.Operation'Enum_Rep (Set_Value), length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0, 0, 17, 4096];
      CuBit.Memory_Loans.Call_Lending
        (Service, Small_Buf, Writable => False, Request => Msg, Reply => Reply_Msg, OK => Sent);
      Check (Sent and then Reply_Msg.tag.label = 16#F001#, "short mapping rejected");
      CuBit.Memory_Loans.Close (Small_Buf);
      for Op in CuBit.Config_Protocol.Operation loop
         declare
            Shared : String (1 .. 17) with Import, Address => Loan_Buf.Base;
         begin
            Shared := "test.config.value";
         end;
         Msg := NULL_MESSAGE;
         Msg.tag := (label => CuBit.Config_Protocol.Operation'Enum_Rep (Op), length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, 17, 0];
         CuBit.Memory_Loans.Call_Lending
           (Service, Loan_Buf, Writable => False, Request => Msg, Reply => Reply_Msg, OK => Sent);
         Check (Sent and then Reply_Msg.tag.label =
                  (if Op in Set_Value | Delete_Value then 16#F000# else 16#F001#),
                "read-only memory handle permits input but forbids output");
      end loop;
      CuBit.Memory_Loans.Close (Loan_Buf);
   end Check_Data_Protocol;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Check_Data_Protocol;
   Query (Probe, "", Value, Result);
   Check (Result = OK, "explicit wildcard read grant");
   -- A data reader cannot install or revoke policy. Huge untrusted counts
   -- must be denied before narrowing to Natural or inspecting grant memory.
   Msg.tag := (label => 16#0080#, length => 4, protocol => 0, ipc => <>, reserved => 0);
   Msg.words := [others => Unsigned_64'Last];
   Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
   Check (Msg.tag.label = Status'Enum_Rep (Denied), "reader cannot install ACL");
   Msg.tag := (label => 16#0081#, length => 1, protocol => 0, ipc => <>, reserved => 0);
   Msg.words := [others => Unsigned_64'Last];
   Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
   Check (Msg.tag.label = Status'Enum_Rep (Denied), "reader cannot revoke ACL");
   Write ("test.config.value", Fixture, Write_Status);
   Check (Write_Status = Settings.Done, "fixture write");
   Write ("test.configuration", Fixture, Write_Status);
   Check (Write_Status = Settings.Refused, "component-boundary write denial");
   Write ("desktop.appearance.v1", Fixture, Write_Status);
   Check (Write_Status = Settings.Refused, "global read is not write");
   Query (Read_Value, "test.config.value", Value, Result);
   Check (Result = OK and then Value.Data (1 .. Value.Length) = Fixture, "owned result");
   Query (List_Keys, "test.config", Value, Result);
   Check (Result = OK and then Value.Data (1 .. Value.Length) = "test.config.value" & ASCII.LF, "listing");
   Query (Read_Value, "test.config.absent", Value, Result);
   Check (Result = Missing, "missing distinct from denial");
   Query (Read_Value, "test.config.value", Value, Result, In_Context => 1);
   Check (Result = Invalid_Request, "no context fallback");
   Write ("test.config.large", Max_Value_Fixture, Write_Status);
   Check (Write_Status = Settings.Done, "max-value fixture");
   Query (Read_Value, "test.config.large", Value, Result);
   Check (Result = OK and then Value.Length = 4096
          and then Value.Data (1 .. 4096) = Max_Value_Fixture, "full 4096-byte value");
   -- Invalid lengths, missing handles, and read-only handles must be rejected.
   Msg := NULL_MESSAGE;
   Msg.tag := (label => Operation'Enum_Rep (Read_Value), length => 4,
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words := [0 => 0, 1 => 0, 2 => 1, 3 => 0];
   Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
   Check (Msg.tag.label = Status'Enum_Rep (Invalid_Request), "missing handle");
   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Created);
   Check (Created, "readonly fixture");
   Msg := NULL_MESSAGE;
   Msg.tag := (label => Operation'Enum_Rep (Read_Value), length => 4,
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words := [0 => 0, 1 => 0, 2 => 1, 3 => 0];
   CuBit.Memory_Loans.Call_Lending
     (Service, Loan_Buf, Writable => False, Request => Msg, Reply => Reply_Msg, OK => Sent);
   Check (Sent and then Reply_Msg.tag.label = Status'Enum_Rep (Invalid_Request),
          "readonly memory handle rejected");
   Msg := NULL_MESSAGE;
   Msg.tag := (label => Operation'Enum_Rep (Read_Value), length => 4,
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words := [0 => 0, 1 => 0, 2 => Unsigned_64'Last, 3 => 0];
   CuBit.Memory_Loans.Call_Lending
     (Service, Loan_Buf, Writable => True, Request => Msg, Reply => Reply_Msg, OK => Sent);
   Check (Sent and then Reply_Msg.tag.label = Status'Enum_Rep (Invalid_Request),
          "oversized request length");
   CuBit.Memory_Loans.Close (Loan_Buf);
   for I in 0 .. 59 loop
      declare
         A : constant Character := Character'Val (Character'Pos ('a') + (I / 26));
         B : constant Character := Character'Val (Character'Pos ('a') + (I mod 26));
         Key : constant String := "test.config.list." & A & B &
           ".padding.padding.padding.padding.padding.padding.padding";
      begin
         Write (Key, Fixture, Write_Status);
         Check (Write_Status = Settings.Done, "list fixture");
      end;
   end loop;
   Query (List_Keys, "test.config.list", Value, Result);
   Check (Result = Too_Large and Value.Length = 0, "no truncated enumeration");
   declare
      Cursor : Natural := 0;
      Pages : Natural := 0;
      Total_Keys : Natural := 0;
   begin
      loop
         Settings.Inspection.Inspect_Page
           (Config, "test.config.list", Machine_Context, Cursor, Value, Result);
         Check (Result = OK and then Value.Length > 0, "paged list ok");
         Pages := Pages + 1;
         for J in 1 .. Value.Length loop
            if Value.Data (J) = ASCII.LF then
               Total_Keys := Total_Keys + 1;
            end if;
         end loop;
         exit when Cursor = 0 or else Pages > 16;
      end loop;
      Check (Cursor = 0 and then Pages >= 2 and then Total_Keys = 60,
             "paginated enumeration complete");
   end;
   -- End-to-end source interpreter -> shared adapter -> kernel -> Config.
   CCL.Catalog.Initialize (Catalog); CCL.Catalog.Initialize (Grants);
   CCL_Config_Bindings.Install (Catalog, Grants, Installed);
   Check (Installed, "catalog installation");
   Evaluate ("(config.get ""test.config.value"")", 1024, Catalog, Grants, Host, Outcome);
   Check (CCL.Sessions.Result_Image (Outcome) = "String: " & Fixture, "CCL native value");
   debugPrint ("TEST: PASS config-inspection" & ASCII.LF);
   CuBit.Process_Calls.Exit_Process;
end Main;
