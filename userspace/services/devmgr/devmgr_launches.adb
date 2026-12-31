------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  The children devmgr launches - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Bootstrap_ABI;
with CuBit.Handles.Control;
with CuBit.Monotonic;
with CuBit.Input;
with CuBit.Launch_Arguments;
with CuBit.Launch_Envelopes;
with CuBit.Launch_Failure_Text;
with CuBit.Startup_Builder;
with CuBit.Introduction_Ledgers;
with CuBit.Late_Introduction;
with CuBit.Handles.IPC;
with CuBit.Process_IDs.Text;
with Devmgr_Children;

package body Devmgr_Launches is

   package HC renames CuBit.Handles.Control;
   package ST renames CuBit.Startup_Tables;
   package SB renames CuBit.Startup_Builder;
   package LE renames CuBit.Launch_Envelopes;
   package LC renames Launch_Configuration;
   use type H.Refusal;
   use type ST.Name;

   Spawner : H.Process;
   Roles   : H.Notification;
   --  Refused launch steps not yet forwarded (Forward_Refusals).
   Refusal_Capacity : constant := 16;
   Refusal_Bytes    : constant := 160;
   type Refusal_Line is record
      Text   : String (1 .. Refusal_Bytes) := [others => ' '];
      Length : Natural range 0 .. Refusal_Bytes := 0;
   end record;
   Kept_Refusals : array (1 .. Refusal_Capacity) of Refusal_Line;
   Kept_Count    : Natural range 0 .. Refusal_Capacity := 0;
   Lost_Refusals : Natural := 0;

   --  Names for the log ('Image of an enumeration is its position in
   --  this runtime).
   function Text (Why : H.Refusal) return String is
     (case Why is
         when H.ABI.Invalid_Handle      => "invalid handle",
         when H.ABI.Stale_Handle        => "stale handle",
         when H.ABI.Revoked_Handle      => "revoked handle",
         when H.ABI.Wrong_Kind          => "wrong kind",
         when H.ABI.Insufficient_Rights => "insufficient rights",
         when H.ABI.Would_Amplify       => "would amplify",
         when H.ABI.Not_Transferable    => "not transferable",
         when H.ABI.Limit_Reached       => "handle limit reached",
         when H.ABI.Table_Full          => "table full",
         when H.ABI.Out_Of_Memory       => "out of memory",
         when H.ABI.Sealed              => "sealed",
         when H.ABI.Target_Gone         => "target gone",
         when H.ABI.Not_Accepted        => "not accepted",
         when H.ABI.Invalid_Argument    => "invalid argument",
         when H.ABI.Not_Permitted       => "not permitted",
         when H.ABI.Named_Twice         => "named twice",
         when H.ABI.Bound_To_Holder     => "bound to its holder",
         when H.ABI.Write_With_Execute  => "write with execute",
         when H.ABI.Adoption_Not_Accepted => "adoption not accepted",
         when H.ABI.Domain_Frozen       => "domain frozen",
         when H.ABI.Cross_Domain_Refused => "cross-domain refused");
   function Text (Outcome : SB.Mint_Outcome) return String is
     (case Outcome is
         when SB.Granted           => "granted",
         when SB.Refused_By_Policy => "refused by policy",
         when SB.Not_Available     => "not available",
         when SB.Timed_Out         => "timed out",
         when SB.Limit_Reached     => "handle limit reached",
         when SB.Out_Of_Memory     => "out of memory");
   function Text (Status : SB.Build_Status) return String is
     (case Status is
         when SB.Ready                  => "ready",
         when SB.Not_A_Declaration      => "not a declaration",
         when SB.Too_Many_Entries       => "too many entries",
         when SB.Reserved_Name_Declared => "reserved name declared",
         when SB.Bad_Self_Handle        => "bad self handle",
         when SB.Required_Refused       => "required capability refused",
         when SB.Minter_Fault           => "minter fault");

   --  A refused launch step: on the console now, as a warning later.
   procedure Refusal (Text : String) is
   begin
      CuBit.Messages.debugPrint (Text & ASCII.LF);
      if Kept_Count = Refusal_Capacity then
         if Lost_Refusals < Natural'Last then
            Lost_Refusals := Lost_Refusals + 1;
         end if;
         return;
      end if;
      Kept_Count := Kept_Count + 1;
      declare
         Line : Refusal_Line renames Kept_Refusals (Kept_Count);
      begin
         Line.Length := Natural'Min (Text'Length, Refusal_Bytes);
         Line.Text (1 .. Line.Length) := Text (Text'First .. Text'First + Line.Length - 1);
      end;
   end Refusal;

   procedure Forward_Refusals is
   begin
      for I in 1 .. Kept_Count loop
         Warn (Kept_Refusals (I).Text (1 .. Kept_Refusals (I).Length));
      end loop;
      Kept_Count := 0;
      if Lost_Refusals > 0 then
         Warn ("devmgr:" & Natural'Image (Lost_Refusals) &
               " more launch refusals (see the serial console)");
         Lost_Refusals := 0;
      end if;
   end Forward_Refusals;

   --  Service roles devmgr resolves (the catalog's service numbers fit).
   Maximum_Role : constant := 127;
   Services : array (Unsigned_32 range 0 .. Maximum_Role) of H.Endpoint :=
     [others => H.No_Endpoint];

   type Answer_Kind is (Copy_Answer, Placed_Answer, Withheld);
   type Prepared is record
      Label  : ST.Name;
      Kind   : Answer_Kind := Copy_Answer;
      Copy   : H.Derivation;
      Placed : H.Interrupt := H.No_Interrupt;
   end record;
   subtype Prepared_Count is Natural range 0 .. ST.Maximum_Entries;
   type Prepared_Array is array (1 .. ST.Maximum_Entries) of Prepared;

   type Launch is record
      Used            : Boolean := False;
      Spawned         : HC.Spawned_Child;
      Manifest        : Driver_Manifests.Manifest;
      Answers         : Prepared_Array;
      Answer_Total    : Prepared_Count := 0;
      Bootstrap_Words : HC.Bootstrap_Words (1 .. ST.Maximum_Entries) := [others => 0];
      Bootstrap_Count : Natural range 0 .. ST.Maximum_Entries := 0;
      Envelope_Mem    : Unsigned_64 := H.ABI.No_Handle;
      Envelope_Bytes  : Unsigned_64 := 0;
      Payload         : LC.Encoded;
      Name        : String (1 .. Devmgr_Children.Name_Bytes) := [others => ' '];
      Name_Length : Natural range 0 .. Devmgr_Children.Name_Bytes := 0;
      --  PWR-003: its declared root-stop stage is Power_Tail.
      Tail        : Boolean := False;
      --  Give_Service_Later: the role answered later, and its badge.
      Later_Role  : Unsigned_32 := 0;
      Later_Tag   : Unsigned_64 := 0;
      Later       : Boolean := False;
      --  A decision was kept: it gets the introducer endpoint.
      Late_Kept   : Boolean := False;
      --  Granted DRIVER_WIFI at launch: gets the introducer so it may call
      --  Refresh_Wifi_Request after a live wifi.svc hot-swap.
      Wifi_Granted : Boolean := False;
   end record;

   type Wifi_Client_Entry is record
      Used   : Boolean := False;
      Holder : Unsigned_64 := 0;
      Rights : H.Rights := H.Read_Write;
   end record;
   Wifi_Clients : array (1 .. Capacity) of Wifi_Client_Entry;

   Launches : array (Child range 1 .. Child'Last) of Launch;

   function Name_Of (Item : Child) return String is
     (Launches (Item).Name (1 .. Launches (Item).Name_Length));

   function Used (Item : Child) return Boolean is (Launches (Item).Used);
   procedure Set_Power_Tail (Item : Child) is
   begin
      Launches (Item).Tail := True;
   end Set_Power_Tail;
   function Power_Tail (Item : Child) return Boolean is (Launches (Item).Tail);

   procedure Configure (Process_Root : H.Process; Notifications : H.Notification) is
   begin
      Spawner := Process_Root;
      Roles := Notifications;
   end Configure;

   procedure Provide (Role : Unsigned_32; Service : H.Endpoint) is
   begin
      if Role <= Maximum_Role then
         Services (Role) := Service;
      end if;
   end Provide;

   function Service_Of (Role : Unsigned_32) return H.Endpoint is
     (if Role <= Maximum_Role then Services (Role) else H.No_Endpoint);

   function Spawn
     (Name : String; Image : System.Address; Bytes : Unsigned_64) return Child
   is
      Slot : Child := No_Child;
   begin
      for C in Launches'Range loop
         if not Launches (C).Used then
            Slot := C;
            exit;
         end if;
      end loop;
      if Slot = No_Child or else Bytes = 0 or else Bytes >= Unsigned_64 (Natural'Last) then
         return No_Child;
      end if;
      declare
         L : Launch renames Launches (Slot);
         Contents : constant CCL.Resource_Sections.Byte_Array (1 .. Natural (Bytes))
           with Import, Address => Image;
      begin
         L := (others => <>);
         L.Manifest := Driver_Manifests.Read (Contents);
         --  Typed parameters come only from procmgr's startup plan; devmgr
         --  has none to give, so such a program is refused here, typed,
         --  rather than started without them.
         if L.Manifest.Declares_Parameters then
            Refusal ("devmgr: spawn refused: " & Name & " (" &
                     CuBit.Launch_Failure_Text.Explanation (CuBit.Launch_Arguments.Parameters_Missing) &
                     "; only procmgr gives typed parameters)");
            return No_Child;
         end if;
         declare
            Answer : constant HC.Spawn_Result :=
              HC.Spawn (Spawner, Image, Bytes, Name, CuBit.Process_IDs.No_Process,
                        L.Manifest.Declared.Limit);
         begin
            if not Answer.Spawned then
               Refusal ("devmgr: spawn refused: " & Name & " (" &
                        Text (Answer.Why) & ")");
               return No_Child;
            end if;
            L.Spawned := Answer.Value;
         end;
         L.Used := True;
         L.Name_Length := Natural'Min (Name'Length, Devmgr_Children.Name_Bytes);
         L.Name (1 .. L.Name_Length) := Name (Name'First .. Name'First + L.Name_Length - 1);
         Devmgr_Children.Remember (L.Spawned.Child, Name);
      end;
      return Slot;
   end Spawn;

   function PID (Item : Child) return Process_ID is (Launches (Item).Spawned.Child);
   function Control (Item : Child) return H.Process is (Launches (Item).Spawned.Control);
   function Mailbox (Item : Child) return H.Endpoint is (Launches (Item).Spawned.Mailbox);
   function Child_Self (Item : Child) return H.Foreign_Handle is
     (Launches (Item).Spawned.Child_Self);
   function Child_Self_Process (Item : Child) return H.Foreign_Handle is
     (Launches (Item).Spawned.Child_Self_Process);
   function Child_Self_Recv (Item : Child) return H.Foreign_Handle is
     (Launches (Item).Spawned.Child_Self_Recv);

   function Config_Total (Item : Child) return Driver_Manifests.Scope_Count is
     (Launches (Item).Manifest.Config_Total);
   function Config_Scope (Item : Child; Index : Positive) return Driver_Manifests.Config_Scope is
     (Launches (Item).Manifest.Config_Scopes (Index));

   function Interrupt_Of (Item : Child) return Driver_Manifests.Interrupt_Request is
     (Driver_Manifests.Interrupt_Of (Launches (Item).Manifest));

   function Devices_Of (Item : Child) return CCL.Device_Sections.Match_Table is
     (Launches (Item).Manifest.Devices);

   function Declares (Item : Child; Name : String) return Boolean is
     (Name'Length <= ST.Maximum_Name_Bytes
      and then Launches (Item).Manifest.Startup_Found
      and then ST.Find (Launches (Item).Manifest.Declared, ST.To_Name (Name)) /= 0);

   procedure Remember_Answer (Item : Child; Answer : Prepared) is
      L : Launch renames Launches (Item);
   begin
      for I in 1 .. L.Answer_Total loop
         if L.Answers (I).Label = Answer.Label then
            L.Answers (I) := Answer;
            return;
         end if;
      end loop;
      if L.Answer_Total < ST.Maximum_Entries then
         L.Answer_Total := L.Answer_Total + 1;
         L.Answers (L.Answer_Total) := Answer;
      end if;
   end Remember_Answer;

   --  Whether Name is a binding the child declares; reported when not (a
   --  launcher and a manifest that disagree on a name leave the entry
   --  unanswered: required, the launch fails).
   function Declared (Item : Child; Name : String) return Boolean is
   begin
      if Declares (Item, Name) then
         return True;
      end if;
      Refusal ("devmgr: " & Name_Of (Item) & " declares no startup capability """ &
               Name & """; devmgr's answer for it is dropped");
      return False;
   end Declared;

   procedure Give (Item : Child; Name : String; Copy : H.Derivation) is
   begin
      if Declared (Item, Name) then
         Remember_Answer (Item, (Label => ST.To_Name (Name), Kind => Copy_Answer,
                                 Copy => Copy, Placed => <>));
      end if;
   end Give;

   procedure Withhold (Item : Child; Name : String) is
   begin
      if Name'Length in 1 .. ST.Maximum_Name_Bytes then
         Remember_Answer (Item, (Label => ST.To_Name (Name), Kind => Withheld,
                                 Copy => <>, Placed => <>));
      end if;
   end Withhold;

   procedure Give_Placed (Item : Child; Name : String; Placed : H.Interrupt) is
   begin
      if Declared (Item, Name) then
         Remember_Answer (Item, (Label => ST.To_Name (Name), Kind => Placed_Answer,
                                 Copy => <>, Placed => Placed));
      end if;
   end Give_Placed;

   --  The label of the first declared entry of Kind, or an empty name.
   --  The label of its N-th declared binding of Kind, or an empty name.
   function Nth_Of (Item : Child; Kind : ST.Capability_Kind; N : Positive) return ST.Name is
      L : Launch renames Launches (Item);
      Seen : Natural := 0;
      use type ST.Capability_Kind;
   begin
      if L.Manifest.Startup_Found then
         for I in 1 .. L.Manifest.Declared.Count loop
            if L.Manifest.Declared.Entries (I).Kind = Kind then
               Seen := Seen + 1;
               if Seen = N then
                  return L.Manifest.Declared.Entries (I).Label;
               end if;
            end if;
         end loop;
      end if;
      return (others => <>);
   end Nth_Of;

   function First_Of (Item : Child; Kind : ST.Capability_Kind) return ST.Name is
     (Nth_Of (Item, Kind, 1));

   function Give_Nth
     (Item : Child; Kind : ST.Capability_Kind; N : Positive; Copy : H.Derivation) return Boolean
   is
      Label : constant ST.Name := Nth_Of (Item, Kind, N);
   begin
      if Label.Length = 0 then
         return False;
      end if;
      Remember_Answer (Item, (Label => Label, Kind => Copy_Answer, Copy => Copy, Placed => <>));
      return True;
   end Give_Nth;

   procedure Give_Service (Item : Child; Role : Unsigned_32; Copy : H.Derivation) is
      L : Launch renames Launches (Item);
      use type ST.Capability_Kind;
      use type Driver_Manifests.Source_Kind;
   begin
      if not L.Manifest.Startup_Found then
         return;
      end if;
      for I in 1 .. L.Manifest.Declared.Count loop
         if L.Manifest.Declared.Entries (I).Kind = ST.Endpoint then
            declare
               Origin : constant Driver_Manifests.Source := Driver_Manifests.Source_Of (L.Manifest, I);
            begin
               if Origin.Kind = Driver_Manifests.Capability_Source
                 and then L.Manifest.Capabilities (Origin.Index).Service = Role
               then
                  Remember_Answer (Item, (Label => L.Manifest.Declared.Entries (I).Label,
                                          Kind => Copy_Answer, Copy => Copy, Placed => <>));
               end if;
            end;
         end if;
      end loop;
   end Give_Service;

   ---------------------------------------------------------------------------
   --  Late introduction (CuBit.Late_Introduction).
   ---------------------------------------------------------------------------
   package LIL renames CuBit.Introduction_Ledgers;
   package LI renames CuBit.Late_Introduction;
   package IPC renames CuBit.Handles.IPC;
   use type LIL.Delivery, IPC.Reply_Outcome;
   Late : LIL.Ledger := LIL.Empty;
   Late_Replies : array (LIL.Slot) of H.Reply := [others => H.No_Reply];

   --  The rights a decision keeps, as the ledger's mask (Read 1, Write 2).
   function Mask_Of (Kept : H.Rights) return Unsigned_64 is
     ((if Kept.Read then 1 else 0) or (if Kept.Write then 2 else 0));
   function Rights_From (Mask : Unsigned_64) return H.Rights is
     ((Read => (Mask and 1) /= 0, Write => (Mask and 2) /= 0, others => False));

   function Late_Copy (D : LIL.Decision; Service : H.Endpoint) return H.Derivation is
     (if D.Tag /= 0 then H.Badged (Service, Rights_From (D.Rights), D.Tag)
      else H.Copy (Service, Rights_From (D.Rights)));

   function Answer (Label : Unsigned_32) return CuBit.Messages.Message is
     ((tag => (label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [others => 0], senderDomain => <>));

   procedure Give_Service_Later (Item : Child; Role : Unsigned_32; Tag : Unsigned_64) is
   begin
      Launches (Item).Later_Role := Role;
      Launches (Item).Later_Tag := Tag;
      Launches (Item).Later := True;
   end Give_Service_Later;

   procedure Introduce (Role : Unsigned_32; Service : H.Endpoint) is
      S : LIL.Slot_Count;
      From : LIL.Slot := LIL.Slot'First;
   begin
      if not H.Valid (Service) then
         return;
      end if;
      loop
         S := LIL.Next_For (Late, Unsigned_64 (Role), From);
         exit when S = 0;
         if Late (S).Way = LIL.Saved_Reply then
            declare
               Sent : constant IPC.Reply_Result := IPC.Reply_Saved_With
                 (Late_Replies (S), Answer (LI.Introduced), [IPC.Copied (Late_Copy (Late (S), Service))]);
            begin
               CuBit.Messages.debugPrint
                 ("devmgr: pid" & CuBit.Process_IDs.Text.Image (CuBit.Process_IDs.From_Word (Late (S).Holder)) &
                  (if Sent.Outcome = IPC.Transferred then " introduced late to role" else
                     " not introduced (undelivered) to role") &
                  Unsigned_32'Image (Role) & ASCII.LF);
               Late_Replies (S) := H.No_Reply;
               LIL.Remove (Late, S);
            end;
         end if;
         exit when S = LIL.Slot'Last;
         From := S + 1;
      end loop;
   end Introduce;

   procedure Await (From : Process_ID; Request : CuBit.Messages.Message) is
      S : LIL.Slot_Count := 0;
      Ignore : Unsigned_64;
   begin
      if Request.tag.length = LI.Await_Words then
         S := LIL.Find (Late, CuBit.Process_IDs.To_Word (From), Request.words (LI.Index_Word));
      end if;
      if S = 0 then
         CuBit.Messages.debugPrint
           ("devmgr: pid" & CuBit.Process_IDs.Text.Image (From) &
            " asked to be introduced for an entry it was not started without (refused)" & ASCII.LF);
         Ignore := CuBit.Messages.reply (From, Answer (LI.Not_Declared));
         return;
      elsif Late (S).Waiting then
         Ignore := CuBit.Messages.reply (From, Answer (LI.Withdrawn));
         return;
      end if;
      if Late (S).Role <= Unsigned_64 (Unsigned_32'Last)
        and then H.Valid (Service_Of (Unsigned_32 (Late (S).Role)))
      then
         declare
            Sent : constant IPC.Reply_Result := IPC.Reply_With
              (From, Answer (LI.Introduced),
               [IPC.Copied (Late_Copy (Late (S), Service_Of (Unsigned_32 (Late (S).Role))))]);
         begin
            if Sent.Outcome = IPC.Refused then
               Ignore := CuBit.Messages.reply (From, Answer (LI.Withdrawn));
            end if;
            LIL.Remove (Late, S);
         end;
         return;
      end if;
      declare
         Saved : constant IPC.Saved_Reply := IPC.Save_Reply;
      begin
         if Saved.Saved then
            Late_Replies (S) := Saved.Handle;
            LIL.Set_Waiting (Late, S);
         else
            Ignore := CuBit.Messages.reply (From, Answer (LI.Withdrawn));
            LIL.Remove (Late, S);
         end if;
      end;
   end Await;

   procedure Remember_Wifi_Client (Process : Process_ID; Rights : H.Rights) is
      Word : constant Unsigned_64 := CuBit.Process_IDs.To_Word (Process);
   begin
      if Word = 0 then
         return;
      end if;
      for E of Wifi_Clients loop
         if E.Used and then E.Holder = Word then
            E.Rights := Rights;
            return;
         end if;
      end loop;
      for E of Wifi_Clients loop
         if not E.Used then
            E := (Used => True, Holder => Word, Rights => Rights);
            return;
         end if;
      end loop;
   end Remember_Wifi_Client;

   procedure Refresh_Wifi (From : Process_ID; Request : CuBit.Messages.Message) is
      Word    : constant Unsigned_64 := CuBit.Process_IDs.To_Word (From);
      Allowed : Boolean := False;
      Rights  : H.Rights := H.Read_Write;
      Service : H.Endpoint;
      Ignore  : Unsigned_64;
      use type CuBit.Process_IDs.Process_ID, IPC.Reply_Outcome;
      pragma Unreferenced (Ignore);
   begin
      if Request.tag.length /= LI.Refresh_Wifi_Words or else Word = 0 then
         Ignore := CuBit.Messages.reply (From, Answer (LI.Not_Declared));
         return;
      end if;
      for E of Wifi_Clients loop
         if E.Used and then E.Holder = Word then
            Allowed := True;
            Rights := E.Rights;
            exit;
         end if;
      end loop;
      if not Allowed then
         Ignore := CuBit.Messages.reply (From, Answer (LI.Not_Declared));
         return;
      end if;
      Service := Service_Of (Unsigned_32 (CuBit.Messages.DRIVER_WIFI));
      if CuBit.Messages.Registered_Driver (CuBit.Messages.DRIVER_WIFI) = CuBit.Process_IDs.No_Process
        or else not H.Valid (Service)
      then
         Ignore := CuBit.Messages.reply (From, Answer (LI.Withdrawn));
         return;
      end if;
      declare
         Sent : constant IPC.Reply_Result :=
           IPC.Reply_With (From, Answer (LI.Introduced), [IPC.Copied (H.Copy (Service, Rights))]);
      begin
         if Sent.Outcome = IPC.Refused then
            Ignore := CuBit.Messages.reply (From, Answer (LI.Withdrawn));
         end if;
      end;
   end Refresh_Wifi;

   procedure Forget_Introductions (Process : Process_ID) is
      Word : constant Unsigned_64 := CuBit.Process_IDs.To_Word (Process);
      Ignore : IPC.Close_Result;
   begin
      if Word = LIL.No_Holder then
         return;
      end if;
      for E of Wifi_Clients loop
         if E.Used and then E.Holder = Word then
            E := (others => <>);
         end if;
      end loop;
      for S in LIL.Slot loop
         if LIL.Used (Late (S)) and then Late (S).Holder = Word and then H.Valid (Late_Replies (S)) then
            Ignore := IPC.Close (Late_Replies (S));
            Late_Replies (S) := H.No_Reply;
         end if;
      end loop;
      LIL.Forget (Late, Word);
   end Forget_Introductions;

   function Resources_Of (Item : Child) return CCL.Resource_Sections.Section_Plan is
     (if Launches (Item).Manifest.Resources_Found then Launches (Item).Manifest.Resources
      else (others => <>));

   function Give_First
     (Item : Child; Kind : ST.Capability_Kind; Copy : H.Derivation) return Boolean
   is
      Label : constant ST.Name := First_Of (Item, Kind);
   begin
      if Label.Length = 0 then
         return False;
      end if;
      Remember_Answer (Item, (Label => Label, Kind => Copy_Answer, Copy => Copy, Placed => <>));
      return True;
   end Give_First;

   function Give_First_Placed
     (Item : Child; Kind : ST.Capability_Kind; Placed : H.Interrupt) return Boolean
   is
      Label : constant ST.Name := First_Of (Item, Kind);
   begin
      if Label.Length = 0 then
         return False;
      end if;
      Remember_Answer (Item, (Label => Label, Kind => Placed_Answer, Copy => <>, Placed => Placed));
      return True;
   end Give_First_Placed;

   function Enqueue_Word (Item : Child; Word : Unsigned_64) return Unsigned_64;
   function Enqueue_Word (Item : Child; Word : Unsigned_64) return Unsigned_64 is
      L : Launch renames Launches (Item);
   begin
      if L.Bootstrap_Count = ST.Maximum_Entries then
         return 0;
      end if;
      L.Bootstrap_Count := L.Bootstrap_Count + 1;
      L.Bootstrap_Words (L.Bootstrap_Count) := Word;
      return Bootstrap_ABI.Pending_Word (Unsigned_64 (L.Bootstrap_Count));
   end Enqueue_Word;

   function Place (Item : Child; Copy : H.Derivation) return Unsigned_64 is
      Result : constant HC.Derive_Result := HC.Derive_Handle (Copy);
      Pending : Unsigned_64;
   begin
      if Result.Derived then
         Pending := Enqueue_Word (Item, Result.Word);
         if Pending /= 0 then
            return Pending;
         end if;
         declare
            Ignore : CuBit.Handles.IPC.Close_Result;
         begin
            Ignore := CuBit.Handles.IPC.Close_Word (Result.Word);
         end;
         Refusal ("devmgr: bootstrap queue full for " & Name_Of (Item));
         return 0;
      end if;
      Refusal ("devmgr: install refused for " & Name_Of (Item) & " (" &
               Text (Result.Why) & ")");
      return 0;
   end Place;

   procedure Set_Payload (Item : Child; Block : LC.Encoded) is
   begin
      Launches (Item).Payload := Block;
   end Set_Payload;

   ---------------------------------------------------------------------------
   --  Building the startup table
   ---------------------------------------------------------------------------
   function Rights_Of (Kind : CCL.Resource_Sections.Rights_Kind) return H.Rights is
     (case Kind is
         when CCL.Resource_Sections.Read_Only  => H.Read_Only,
         when CCL.Resource_Sections.Write_Only => H.Write_Only,
         when CCL.Resource_Sections.Read_Write => H.Read_Write);

   function Outcome_Of (Why : H.Refusal) return SB.Mint_Outcome is
     (case Why is
         when H.ABI.Limit_Reached | H.ABI.Table_Full => SB.Limit_Reached,
         when H.ABI.Out_Of_Memory => SB.Out_Of_Memory,
         when others => SB.Refused_By_Policy);

   type Context is record
      Item : Child := No_Child;
   end record;

   procedure Install_Copy
     (Item : Child; Copy : H.Derivation; Handle : out Unsigned_64;
      Outcome : out SB.Mint_Outcome)
   is
      L : Launch renames Launches (Item);
      use type ST.Limit_Kind;
   begin
      Handle := 0;
      if L.Manifest.Startup_Found
        and then L.Manifest.Declared.Limit.Kind = ST.At_Most
        and then Unsigned_32 (3 + L.Bootstrap_Count) >= ST.Effective_Limit (L.Manifest.Declared.Limit)
      then
         Outcome := SB.Limit_Reached;
         return;
      end if;
      declare
         Result : constant HC.Derive_Result := HC.Derive_Handle (Copy);
      begin
         if Result.Derived then
            Handle := Enqueue_Word (Item, Result.Word);
            if Handle /= 0 then
               Outcome := SB.Granted;
            else
               declare
                  Ignore : CuBit.Handles.IPC.Close_Result;
               begin
                  Ignore := CuBit.Handles.IPC.Close_Word (Result.Word);
               end;
               Outcome := SB.Limit_Reached;
            end if;
         else
            Outcome := Outcome_Of (Result.Why);
         end if;
      end;
   end Install_Copy;

   procedure Mint
     (Into : in out Context; Item : ST.Startup_Entry; Index : ST.Entry_Index;
      Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
   is
      L : Launch renames Launches (Into.Item);
      Origin : constant Driver_Manifests.Source := Driver_Manifests.Source_Of (L.Manifest, Index);
      use type Driver_Manifests.Source_Kind;
      use type ST.Need;
      use type SB.Mint_Outcome;
   begin
      Handle := 0;
      Outcome := SB.Not_Available;
      for I in 1 .. L.Answer_Total loop
         if L.Answers (I).Label = Item.Label then
            case L.Answers (I).Kind is
               when Copy_Answer =>
                  Install_Copy (Into.Item, L.Answers (I).Copy, Handle, Outcome);
               when Placed_Answer =>
                  if H.Valid (L.Answers (I).Placed) then
                     Handle := Enqueue_Word (Into.Item, HC.Interrupt_Word (L.Answers (I).Placed));
                     Outcome := (if Handle = 0 then SB.Limit_Reached else SB.Granted);
                  else
                     Handle := 0;
                     Outcome := SB.Not_Available;
                  end if;
               when Withheld =>
                  Handle := 0;
                  Outcome := SB.Not_Available;
            end case;
            return;
         end if;
      end loop;
      if Origin.Kind /= Driver_Manifests.Capability_Source then
         return;
      end if;
      declare
         Request : constant Driver_Manifests.Capability_Request :=
           L.Manifest.Capabilities (Origin.Index);
      begin
         case Item.Kind is
            when ST.Endpoint =>
               if H.Valid (Service_Of (Request.Service)) then
                  Install_Copy (Into.Item,
                    H.Copy (Service_Of (Request.Service), Rights_Of (Request.Rights)),
                    Handle, Outcome);
                  if Outcome = SB.Granted
                    and then Request.Service = Unsigned_32 (CuBit.Messages.DRIVER_WIFI)
                  then
                     L.Wifi_Granted := True;
                     Remember_Wifi_Client (PID (Into.Item), Rights_Of (Request.Rights));
                  end if;
               elsif L.Later and then Request.Service = L.Later_Role
                 and then Item.Requirement = ST.Optional
               then
                  --  Give_Service_Later: Absent now, the decision kept.
                  declare
                     Into_Slot : LIL.Slot_Count;
                  begin
                     LIL.Keep (Late, (Holder => CuBit.Process_IDs.To_Word (PID (Into.Item)),
                                      Index => Unsigned_64 (Index), Role => Unsigned_64 (Request.Service),
                                      Rights => Mask_Of (Rights_Of (Request.Rights)), Tag => L.Later_Tag,
                                      Way => LIL.Saved_Reply, Waiting => False), Into_Slot);
                     L.Late_Kept := L.Late_Kept or else Into_Slot /= 0;
                  end;
               end if;
            when ST.Notification =>
               --  An input role's publish notification (Read: publication;
               --  Write is registration) carries the input badge, which
               --  Desktop requires of every source report.
               if CuBit.Input.Is_Input_Role (Unsigned_64 (Request.Service))
                 and then Request.Rights in CCL.Resource_Sections.Read_Only
               then
                  Install_Copy (Into.Item,
                    H.Badged (Roles, H.Read_Only, Unsigned_64 (Request.Service), 1,
                              CuBit.Input.Publisher_Tag),
                    Handle, Outcome);
               else
                  Install_Copy (Into.Item,
                    H.Narrowed (Roles, Rights_Of (Request.Rights),
                                Unsigned_64 (Request.Service), 1),
                    Handle, Outcome);
               end if;
            when others =>
               null;
         end case;
      end;
   end Mint;

   procedure Report
     (Into : in out Context; Item : ST.Startup_Entry; Index : ST.Entry_Index;
      Outcome : SB.Mint_Outcome)
   is
      use type SB.Mint_Outcome;
      use type ST.Need;
      function Line return String is
        ("devmgr: " & Name_Of (Into.Item) & " startup capability" & ST.Entry_Index'Image (Index) &
         " """ & String (Item.Label.Text (1 .. Item.Label.Length)) & """ " &
         (if Item.Requirement = ST.Required then "(required) " else "(optional) ") &
         Text (Outcome));
   begin
      if Outcome = SB.Granted then
         null;
      elsif Item.Requirement = ST.Required then
         Refusal (Line);
      else
         --  An optional entry left absent is an ordinary launch.
         CuBit.Messages.debugPrint (Line & ASCII.LF);
      end if;
   end Report;

   procedure Build is new SB.Build (Context, Mint, Report);

   Envelope : LE.Block (1 .. LE.Maximum_Block_Bytes);

   function Install (Item : Child) return Boolean is
      L : Launch renames Launches (Item);
      Length : LE.Block_Length := 0;
      Fits : Boolean := True;
      Into : Context := (Item => Item);
      Built : ST.Table;
      Result : SB.Build_Result;
      use type SB.Build_Status;
   begin
      --  The payload, as little-endian words.
      for W in 1 .. L.Payload.Length loop
         for B in 0 .. LC.Word_Bytes - 1 loop
            Envelope (Length + 1) :=
              Unsigned_8 (Shift_Right (L.Payload.Words (W), 8 * B) and 16#FF#);
            Length := Length + 1;
         end loop;
      end loop;
      if L.Manifest.Startup_Found then
         Build (Into, L.Manifest.Declared,
                HC.Table_Word (L.Spawned.Child_Self),
                HC.Table_Word (L.Spawned.Child_Self_Process),
                HC.Table_Word (L.Spawned.Child_Self_Recv), Built, Result);
         if Result.Status /= SB.Ready then
            Refusal ("devmgr: launch of " & Name_Of (Item) & " refused: startup table " &
                     Text (Result.Status) &
                     (if Result.Index in 1 .. L.Manifest.Declared.Count
                      then " at """ & String (L.Manifest.Declared.Entries (Result.Index).Label.Text
                               (1 .. L.Manifest.Declared.Entries (Result.Index).Label.Length)) &
                           """ (" & Text (Result.Why) & ")"
                      else ""));
            return False;
         end if;
         --  The introducer (CuBit.Late_Introduction): devmgr's endpoint,
         --  badged, after the declared entries, when a decision was kept or
         --  when a child was granted DRIVER_WIFI (so it may refresh after
         --  a live wifi.svc hot-swap).
         if L.Late_Kept or else L.Wifi_Granted then
            declare
               Label : constant ST.Name := ST.To_Name (LI.Binding);
               Handle : Unsigned_64;
               Outcome : SB.Mint_Outcome;
               use type SB.Mint_Outcome;
            begin
               if Built.Count < ST.Maximum_Entries and then ST.Find (Built, Label) = 0 then
                  Install_Copy (Item, H.Badged (Service_Of (Unsigned_32 (CuBit.Messages.DRIVER_DEVMGR)),
                                                H.Read_Write, LI.Introducer_Tag), Handle, Outcome);
                  if Outcome = SB.Granted then
                     Built.Count := Built.Count + 1;
                     Built.Entries (Built.Count) :=
                       (Label => Label, Kind => ST.Endpoint, Requirement => ST.Optional,
                        State => ST.Granted, Handle => Handle);
                  end if;
               end if;
               if ST.Find (Built, Label) = 0 then
                  Refusal ("devmgr: " & Name_Of (Item) & ": no room for its introducer; " &
                           "its optional services stay absent");
                  Forget_Introductions (PID (Item));
               end if;
            end;
         end if;
         declare
            Table : ST.Bytes (1 .. ST.Maximum_Table_Bytes);
            Table_Length : ST.Table_Length;
         begin
            ST.Encode (Built, Table, Table_Length);
            LE.Append (Envelope, Length, Table (1 .. Table_Length), Fits);
         end;
         if not Fits then
            Refusal ("devmgr: launch of " & Name_Of (Item) &
                     " refused: launch block too large");
            return False;
         end if;
      end if;
      L.Envelope_Mem := H.ABI.No_Handle;
      L.Envelope_Bytes := 0;
      if Length = 0 then
         return True;
      end if;
      declare
         Made : Boolean := False;
      begin
         HC.Make_Envelope_Memory
           (Envelope'Address, Unsigned_64 (Length), L.Envelope_Mem, Made);
         if not Made then
            Refusal ("devmgr: launch of " & Name_Of (Item) &
                     " refused: could not pack launch envelope memory");
            return False;
         end if;
         L.Envelope_Bytes := Unsigned_64 (Length);
      end;
      return True;
   end Install;

   Unlimited : constant Unsigned_64 := 0;

   function Resume (Item : Child) return Boolean is
      L : Launch renames Launches (Item);
      OK : Boolean;
      Count : constant Natural := L.Bootstrap_Count;
   begin
      if not HC.Resume
        (L.Spawned.Child, L.Spawned.Control, Unlimited, Unlimited,
         Expect_Envelope => True)
      then
         HC.Close_Envelope_Memory (L.Envelope_Mem);
         L.Envelope_Bytes := 0;
         return False;
      end if;
      OK := HC.Deliver_Bootstrap
        (Target          => L.Spawned.Mailbox,
         Words           => L.Bootstrap_Words,
         Count           => Count,
         Deadline_Ms     => CuBit.Monotonic.Milliseconds + 5_000,
         Max_Batch       =>
           (if L.Manifest.Startup_Found
            then Bootstrap_ABI.Max_Batch_Handles
              (Unsigned_64 (ST.Effective_Limit (L.Manifest.Declared.Limit)))
            else H.ABI.Max_Message_Handles),
         Envelope_Mem    => L.Envelope_Mem,
         Envelope_Bytes  => L.Envelope_Bytes,
         Expect_Envelope => True);
      L.Bootstrap_Count := 0;
      HC.Close_Envelope_Memory (L.Envelope_Mem);
      L.Envelope_Bytes := 0;
      return OK;
   end Resume;

   procedure Abandon (Item : Child) is
      L : Launch renames Launches (Item);
      Ignore : Boolean;
   begin
      HC.Close_Bootstrap (L.Bootstrap_Words, L.Bootstrap_Count);
      L.Bootstrap_Count := 0;
      HC.Close_Envelope_Memory (L.Envelope_Mem);
      L.Envelope_Bytes := 0;
      Forget_Introductions (PID (Item));
      Ignore := HC.Kill (L.Spawned.Child, L.Spawned.Control);
   end Abandon;

   procedure Release (Item : Child) is
      L : Launch renames Launches (Item);
      Ignore_Ep : IPC.Close_Result;
      pragma Unreferenced (Ignore_Ep);
   begin
      if not L.Used then
         return;
      end if;
      HC.Close_Bootstrap (L.Bootstrap_Words, L.Bootstrap_Count);
      L.Bootstrap_Count := 0;
      HC.Close_Envelope_Memory (L.Envelope_Mem);
      L.Envelope_Bytes := 0;
      Forget_Introductions (PID (Item));
      if H.Valid (L.Spawned.Mailbox) then
         Ignore_Ep := IPC.Close (L.Spawned.Mailbox);
      end if;
      if H.Valid (L.Spawned.Control) then
         Ignore_Ep := IPC.Close (L.Spawned.Control);
      end if;
      L := (others => <>);
   end Release;

   function Start (Item : Child) return Boolean is
   begin
      if Install (Item) and then Resume (Item) then
         return True;
      end if;
      Refusal ("devmgr: start failed: " & Name_Of (Item) & " (stopped)");
      Abandon (Item);
      return False;
   end Start;

end Devmgr_Launches;
