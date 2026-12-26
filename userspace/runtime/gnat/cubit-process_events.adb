------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Readiness;
with Interfaces; use Interfaces;
with CuBit.Handles.Control;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Streams;
with CuBit.Channel_Bells;

package body CuBit.Process_Events is

   package CE renames CuBit.Child_Exits;
   package CV renames CuBit.Control_Events;
   use type CV.Event_Kind;

   --  CuBit.Messages recognises Stop by itself (it cannot name this
   --  package's units): the same label, length and kind as here.
   pragma Compile_Time_Error
     (CuBit.Messages.Control_Event_Label /= CV.Control_Label
      or else CuBit.Messages.Control_Event_Length /= CV.Control_Words
      or else CuBit.Messages.Stop_Control_Kind /= CV.Control_Kind'Enum_Rep (CV.Stop),
      "CuBit.Messages' control-message constants differ from CuBit.Control_Events");

   subtype Kept_Index is Positive range 1 .. Kept_Events;
   subtype Kept_Count is Natural range 0 .. Kept_Events;

   Exits : array (Kept_Index) of CE.Report;
   Exit_Count : Kept_Count := 0;
   Events : array (Kept_Index) of CV.Event;
   Event_Count : Kept_Count := 0;
   Retain_Raw_Reports : Boolean := False;
   Raw_Reports : array (Kept_Index) of Message;
   Raw_Report_Count : Kept_Count := 0;

   --  Poll reads only while stores have room, so these never drop:
   --  what does not fit stays with the kernel until it does.
   procedure Keep_Exit (Report : CE.Report)
   with Pre => Exit_Count < Kept_Events;
   procedure Keep_Exit (Report : CE.Report) is
   begin
      Exit_Count := Exit_Count + 1;
      Exits (Exit_Count) := Report;
   end Keep_Exit;

   procedure Keep_Event (Item : CV.Event)
   with Pre => Event_Count < Kept_Events;
   procedure Keep_Event (Item : CV.Event) is
   begin
      Event_Count := Event_Count + 1;
      Events (Event_Count) := Item;
   end Keep_Event;

   procedure Keep_Raw_Report (Report : Message)
   with Pre => Raw_Report_Count < Kept_Events;
   procedure Keep_Raw_Report (Report : Message) is
   begin
      Raw_Report_Count := Raw_Report_Count + 1;
      Raw_Reports (Raw_Report_Count) := Report;
   end Keep_Raw_Report;

   function Has_Room return Boolean is
     (Exit_Count < Kept_Events
      and then Event_Count < Kept_Events
      and then (not Retain_Raw_Reports or else Raw_Report_Count < Kept_Events));

   procedure File (Event : Message) is
      Bell_Notice : Boolean;
   begin
      --  The wake notice (IPC-010 option B) goes to CuBit.Channel_Bells.
      CuBit.Channel_Bells.Note_Notice
        (Event.tag.label, Event.tag.length,
         [Event.words (0), Event.words (1), Event.words (2), Event.words (3)], Bell_Notice);
      if Bell_Notice then
         return;
      end if;
      --  The kernel's exit event, or procmgr's notice for a child launched
      --  into the session (its kernel parent is procmgr): only through
      --  procmgr's badge (CE.Is_Exit); a forged notice is dropped.
      if Event.tag.label = CE.Event_Label or else Event.tag.label = CE.Notice_Label then
         if CE.Is_Exit (Event.tag.label, Event.tag.length, Event.authorityTag,
                        Event.words (0), Event.words (1), Event.words (2))
         then
            Keep_Exit (CE.Decode (Event.words (0), Event.words (1), Event.words (2)));
         end if;
      else
         declare
            Item : constant CV.Event :=
              CV.Decode (Event.tag.label, Event.tag.length, Event.words (0), Event.words (1),
                         Event.words (2));
         begin
            case Item.Kind is
               when CV.Grant_Revoked =>
                  --  The default: a ring this process adopted goes back.
                  if not CuBit.Streams.Return_Revoked (Item.Slot, Item.Generation) then
                     Keep_Event (Item);
                  end if;
               when CV.Grant_Returned =>
                  --  The default: a reader of an outlet let go.
                  if not CuBit.Streams.Forget_Returned (Item) then
                     Keep_Event (Item);
                  end if;
               when CV.Control =>
                  --  The program's declared answer to Stop, if any (does
                  --  not return then); otherwise it reads it with Next.
                  CuBit.Messages.Answer_Stop (Event, CuBit.Messages.No_Process);
                  Keep_Event (Item);
               when CV.Not_Ours =>
                  if Retain_Raw_Reports then
                     Keep_Raw_Report (Event);
                  end if;
            end case;
         end;
      end if;
   end File;

   --  KERN-013: drain CAP_PROCESS controls, reports, and grant notices only
   --  when the readiness page's Events counter moved since the last empty drain.
   Last_Produced : CuBit.Readiness.Count := 0;
   Drain_PE      : Boolean := False;

   procedure Drain_Process_Calls;
   procedure Drain_Process_Calls is
      Kind   : Unsigned_64;
      Sender : CuBit.Process_IDs.Process_ID;
      Label  : Unsigned_32;
      Length : Unsigned_8;
      Tag    : Unsigned_64;
      W0, W1, W2, W3 : Unsigned_64;
      Found  : Boolean;
      M      : Message;
   begin
      while Has_Room and then Drain_PE loop
         CuBit.Handles.Control.Take_Control (Kind, Sender, Found);
         if Found then
            M := NULL_MESSAGE;
            M.tag := (label => CV.Control_Label, length => CV.Control_Words,
                      protocol => 0, ipc => No_IPC_Flags, reserved => 0);
            M.words := [Kind, CuBit.Process_IDs.To_Word (Sender), 0, 0];
            File (M);
         else
            CuBit.Handles.Control.Take_Next_Report (Label, Length, W0, W1, W2, W3, Found);
            if Found then
               M := NULL_MESSAGE;
               M.tag := (label => Label, length => Length,
                         protocol => 0, ipc => No_IPC_Flags, reserved => 0);
               M.words := [W0, W1, W2, W3];
               File (M);
            else
               Drain_PE := False;
            end if;
         end if;
      end loop;
      while Has_Room and then CuBit.Handles.Control.Has_Launch_Notices loop
         CuBit.Handles.Control.Take_Exit_Notice (Label, Length, Tag, W0, W1, W2, Found);
         exit when not Found;
         M := NULL_MESSAGE;
         M.tag := (label => Label, length => Length,
                   protocol => 0, ipc => No_IPC_Flags, reserved => 0);
         M.authorityTag := Tag;
         M.words := [W0, W1, W2, 0];
         File (M);
      end loop;
   end Drain_Process_Calls;

   procedure Poll is
      use type CuBit.Readiness.Count;
      Now_Produced : constant CuBit.Readiness.Count :=
        CuBit.Readiness.Produced (CuBit.Readiness.Events);
   begin
      if Now_Produced /= Last_Produced then
         Last_Produced := Now_Produced;
         Drain_PE := True;
      end if;
      Drain_Process_Calls;
   end Poll;

   procedure Serve_Defaults is
      Item : CV.Event;
      Found : Boolean;
   begin
      loop
         Next (Item, Found);
         exit when not Found;
      end loop;
   end Serve_Defaults;

   procedure Take_Exit
     (Process : CuBit.Process_IDs.Process_ID; Found : out Boolean; Report : out CE.Report) is
   begin
      Poll;
      Found := False;
      Report := (others => <>);
      for K in 1 .. Exit_Count loop
         if Exits (K).Process = Process then
            Report := Exits (K);
            Exits (K .. Exit_Count - 1) := Exits (K + 1 .. Exit_Count);
            Exit_Count := Exit_Count - 1;
            Found := True;
            return;
         end if;
      end loop;
   end Take_Exit;

   procedure Next (Item : out CV.Event; Found : out Boolean) is
   begin
      Poll;
      Next_Filed (Item, Found);
   end Next;

   procedure Next_Filed (Item : out CV.Event; Found : out Boolean) is
   begin
      Found := Event_Count > 0;
      if Found then
         Item := Events (1);
         Events (1 .. Event_Count - 1) := Events (2 .. Event_Count);
         Event_Count := Event_Count - 1;
      else
         Item := (Kind => CV.Not_Ours);
      end if;
   end Next_Filed;

   procedure Keep_Unconsumed_Reports (Enabled : Boolean) is
   begin
      Retain_Raw_Reports := Enabled;
      if not Enabled then
         Raw_Report_Count := 0;
      end if;
   end Keep_Unconsumed_Reports;

   procedure Next_Unconsumed_Report
     (Report : out CuBit.Messages.Message;
      Found  : out Boolean)
   is
   begin
      Poll;
      Found := Raw_Report_Count > 0;
      if Found then
         Report := Raw_Reports (1);
         Raw_Reports (1 .. Raw_Report_Count - 1) := Raw_Reports (2 .. Raw_Report_Count);
         Raw_Report_Count := Raw_Report_Count - 1;
      else
         Report := NULL_MESSAGE;
      end if;
   end Next_Unconsumed_Report;

end CuBit.Process_Events;
