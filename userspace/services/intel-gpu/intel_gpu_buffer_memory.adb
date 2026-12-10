with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with Intel_GPU_Physical_Extents;
with Intel_GPU_Supervisor;
with Intel_GPU_Diagnostics;
with Intel_GPU_DMA_Cache;
with CuBit.Monotonic;
package body Intel_GPU_Buffer_Memory is
   package Layout renames Intel_GPU_Buffer_Backing;
   package Replies renames Intel_GPU_Buffer_Reply;
   procedure Configure_Heap
     (Object : in out Pool; Byte_Quota, DMA_Limit, Metadata_Bytes : Unsigned_64;
      Accepted : out Boolean) is
   begin
      Accepted := False;
      if Object.Configured or else Object.Active or else Object.Broken or else
        Object.Serial /= 0 or else not Owner_Ready or else
        not Layout.Heap_Geometry_Valid (Byte_Quota, DMA_Limit, Layout.CPU_Base) or else
        Metadata_Bytes = 0 or else
        Metadata_Bytes mod Extent_Storage.Page_Bytes /= 0
      then return; end if;
      Object.Heap_Limit := Byte_Quota;
      Object.DMA_Limit := DMA_Limit;
      Object.Metadata_Limit := Metadata_Bytes;
      Object.Configured := True;
      Accepted := True;
   end Configure_Heap;
   function Record_Capacity (Object : Pool) return Positive is
     (Records.Capacity (Object.Items));
   procedure Extend_Records
     (Object : in out Pool; Base, Bytes : Unsigned_64; Accepted : out Boolean) is
   begin
      Accepted := False;
      if Object.Active or else Object.Broken or else not Owner_Ready then return; end if;
      Records.Extend (Object.Items, Base, Bytes, Accepted);
   end Extend_Records;
   function Last_Stage (Object : Pool) return Allocation_Stage is (Object.Stage);
   function Pending (Object : Pool) return Boolean is (Object.Active);
   function Local_Work_Pending (Object : Pool) return Boolean is
     (Object.Active);
   function Retirement_Confirmed
     (Object : Pool; Index : Layout.Slot; Generation : Unsigned_32) return Boolean is
     (not Object.Active and then not Object.Broken and then Owner_Ready and then
      Object.Stage = Retired and then Object.Index = Index and then
      Object.Generation = Generation);
   function Result (Object : Pool) return Replies.Backing is
     (if Object.Active or Object.Broken then (Ready => False) else Object.Current);
   procedure Cancel (Object : in out Pool) is
   begin
      Object.Active := False; Object.Broken := True;
      Object.Waiting_Metadata := False;
      Object.Initializing := False;
      Object.Validating := False;
      Object.Current := (Ready => False);
      Intel_GPU_Extent_Replies.Cancel (Object.Assembly);
   end Cancel;
   procedure Initialize_Step (Object : in out Pool) is
      Candidate : constant Replies.Backing := Object.Initialization_Backing;
      Bytes : constant Unsigned_64 := Unsigned_64'Min
        (65_536, Candidate.Bytes - Object.Initialization_Offset);
      Base : constant Unsigned_64 := Candidate.CPU_Address + Object.Initialization_Offset;
      type Memory_Words is array (Natural range <>) of Unsigned_64;
      Memory : Memory_Words (0 .. Natural (Bytes / 8) - 1)
        with Import, Volatile, Address => To_Address (Integer_Address (Base));
   begin
      Object.Stage := Zero_Backing;
      for Page in 0 .. Natural (Bytes / 4096) - 1 loop
         if not Owner_Ready then Cancel (Object); return; end if;
         for Word in 0 .. 511 loop Memory (Page * 512 + Word) := 0; end loop;
      end loop;
      Object.Stage := Flush_Backing;
      if not Owner_Ready or else not Intel_GPU_DMA_Cache.Flush_Range (Base, Bytes)
      then Cancel (Object); return; end if;
      Object.Stage := Readback_Backing;
      for Page in 0 .. Natural (Bytes / 4096) - 1 loop
         if not Owner_Ready then Cancel (Object); return; end if;
         for Word in 0 .. 511 loop
            if Memory (Page * 512 + Word) /= 0 then Cancel (Object); return; end if;
         end loop;
      end loop;
      if not Owner_Ready then Cancel (Object); return; end if;
      Object.Initialization_Offset := Object.Initialization_Offset + Bytes;
      if Object.Initialization_Offset < Candidate.Bytes then return; end if;
      Records.Put (Object.Items, Object.Index,
        (Records.Get (Object.Items, Object.Index) with delta Backing => Candidate));
      Object.Stage := Granted;
      Object.Broken := False;
      Object.Current := Candidate;
      Object.Initializing := False;
      Object.Active := False;
   end Initialize_Step;
   procedure Validate_Step (Object : in out Pool) is
      Candidate : constant Replies.Backing := Object.Initialization_Backing;
      Limit : constant Natural := Object.Validated_Records + Natural'Min
        (64, Records.Capacity (Object.Items) - Object.Validated_Records);
   begin
      Object.Stage := Validate_Backing;
      for I in Object.Validated_Records + 1 .. Limit loop
         declare
            Other : constant Replies.Backing := Records.Get (Object.Items, I).Backing;
         begin
            if Other.Ready and then
              (not Replies.Same_Arena (Other, Candidate) or else
               (Candidate.CPU_Address < Other.CPU_Address + Other.Bytes and then
                Other.CPU_Address < Candidate.CPU_Address + Candidate.Bytes))
            then Cancel (Object); return; end if;
         end;
      end loop;
      Object.Validated_Records := Limit;
      if Limit < Records.Capacity (Object.Items) then return; end if;
      Object.Validating := False;
      Object.Initializing := True;
      Initialize_Step (Object);
   end Validate_Step;
   procedure Finish_Candidate (Object : in out Pool) is
      Candidate : constant Replies.Backing := Replies.From_View (Replies.From_Extents
        (Intel_GPU_Extent_Replies.Result (Object.Assembly), Object.Arena_ID,
         Object.Requested_CPU - Layout.CPU_Base, Object.Requested_Bytes));
   begin
      if not Replies.Valid (Candidate) then Cancel (Object); return; end if;
      Object.Initialization_Backing := Candidate;
      Object.Initialization_Offset := 0;
      Object.Validated_Records := 0;
      Object.Validating := True;
      Validate_Step (Object);
   end Finish_Candidate;

   function Step_Deadline (Object : Pool) return Unsigned_64 is
     (if Object.Started_At > Unsigned_64'Last - 30_000 then Unsigned_64'Last
      else Object.Started_At + 30_000);

   procedure Exchange_Extent (Object : in out Pool) is
      Request : Message := NULL_MESSAGE;
      Accepted : Boolean;
   begin
      if Object.Extent_Index >= Intel_GPU_Extent_Replies.Metadata_Capacity (Object.Assembly) then
         Object.Waiting_Metadata := True;
         Object.Stage := Awaiting_Extent_Metadata;
         return;
      end if;
      Request.tag := (label => Layout.Extent_Request_Label, length => 2,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words := [Unsigned_64 (Object.Extent_Index), Object.Arena_ID, 0, 0];
      Object.Stage := Awaiting_Reply;
      if not Intel_GPU_Supervisor.Call_Once (Request, Step_Deadline (Object)) then
         Cancel (Object);
         return;
      end if;
      Object.Stage := Validate_Reply;
      if Request.tag /= (label => 16#F003#, length => 4, protocol => 0, ipc => <>, reserved => 0) then
         Cancel (Object);
         return;
      end if;
      Intel_GPU_Extent_Replies.Accept_Reply
        (Object.Assembly, [Request.words (0), Request.words (1), Request.words (2), Request.words (3)], Accepted);
      if not Accepted then Cancel (Object); return; end if;
      if not Intel_GPU_Extent_Directory.Valid
        (Intel_GPU_Extent_Replies.Result (Object.Assembly))
      then
         Object.Extent_Index := Object.Extent_Index + 1;
         return;
      end if;
      Object.Mapping := Intel_GPU_Extent_Replies.Result (Object.Assembly);
      Intel_GPU_Diagnostics.Capture
        ("intel-gpu: backing snapshot bytes=" & Unsigned_64'Image
           (Intel_GPU_Extent_Directory.Byte_Count (Object.Mapping)) &
         " arena quota=" & Unsigned_64'Image (Object.Heap_Limit));
      Object.Fetching := False;
      Finish_Candidate (Object);
   end Exchange_Extent;

   procedure Exchange_Allocate (Object : in out Pool) is
      Request : Message := NULL_MESSAGE;
      Accepted : Boolean;
   begin
      Request.tag := (label => Layout.Request_Label, length => 3,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words := [Unsigned_64 (Object.Index), Unsigned_64 (Object.Pages),
                        Unsigned_64 (Object.Generation), 0];
      Object.Stage := Awaiting_Reply;
      if not Intel_GPU_Supervisor.Call_Once (Request, Step_Deadline (Object)) then
         Cancel (Object);
         return;
      end if;
      Object.Stage := Validate_Reply;
      if Request.tag = (label => 16#F002#, length => 0, protocol => 0, ipc => <>, reserved => 0)
        and then Request.words = [0, 0, 0, 0]
      then
         Object.Stage := Submit_Request;
         return;
      elsif Request.tag = (label => 16#F001#, length => 4, protocol => 0, ipc => <>, reserved => 0) then
         if Request.words (0) /= Layout.Denial_Version or else
           Request.words (1) /= Layout.Allocation_Key (Object.Index, Object.Generation) or else
           Request.words (2) /= Unsigned_64 (Object.Pages) * 4096 or else
           Request.words (3) >= Unsigned_64 (Layout.Allocation_Reason'Pos (Layout.Ready))
         then
            Cancel (Object);
            return;
         end if;
         Object.Stage := Denied;
         Object.Active := False; Object.Broken := False;
         Intel_GPU_Diagnostics.Capture
           ("intel-gpu: backing denied check=" & Layout.Allocation_Reason_Name
              (Layout.Allocation_Reason'Val (Request.words (3))) &
            " bytes=" & Request.words (2)'Image &
            " slot=" & Object.Index'Image);
         return;
      elsif Request.tag = (label => 16#F001#, length => 0, protocol => 0, ipc => <>, reserved => 0)
        and then Request.words = [0, 0, 0, 0]
      then
         Object.Stage := Denied;
         Object.Active := False; Object.Broken := False;
         return;
      end if;
      if Request.tag /= (label => 16#F004#, length => 4, protocol => 0, ipc => <>, reserved => 0) or else
        Request.words (3) /= Layout.Allocation_Key (Object.Index, Object.Generation) or else
        Request.words (2) = 0 or else
        Request.words (1) /= Unsigned_64 (Object.Pages) * 4096 or else
        Request.words (0) < Layout.CPU_Base or else
        Request.words (0) mod 4096 /= 0 or else
        Request.words (1) > Object.Heap_Limit or else
        Request.words (0) - Layout.CPU_Base > Object.Heap_Limit - Request.words (1) or else
        (Object.Arena_ID /= 0 and then Object.Arena_ID /= Request.words (2))
      then Cancel (Object); return; end if;
      Object.Requested_CPU := Request.words (0);
      Object.Requested_Bytes := Request.words (1);
      Object.Arena_ID := Request.words (2);
      if Object.Requested_CPU - Layout.CPU_Base + Object.Requested_Bytes >
        Intel_GPU_Extent_Directory.Byte_Count (Object.Mapping)
      then
         declare
            package E renames Intel_GPU_Physical_Extents;
            Required : constant Natural := Natural
              ((Object.Requested_CPU - Layout.CPU_Base + Object.Requested_Bytes - 1) /
                 E.Block_Bytes + 1);
         begin
            Object.Extent_Index := Natural
              (Intel_GPU_Extent_Directory.Byte_Count (Object.Mapping) / E.Block_Bytes);
            if not Intel_GPU_Extent_Directory.Valid (Object.Mapping) then
               Intel_GPU_Extent_Replies.Start
                 (Object.Assembly, Layout.CPU_Base, Object.Arena_ID, Accepted, Required,
                  Object.Heap_Limit, Object.DMA_Limit);
            else
               Intel_GPU_Extent_Replies.Extend (Object.Assembly, Required, Accepted);
            end if;
         end;
         if not Accepted then Cancel (Object); return; end if;
         Object.Fetching := True;
         return;
      end if;
      Finish_Candidate (Object);
   end Exchange_Allocate;

   procedure Exchange_Retire (Object : in out Pool) is
      Request : Message := NULL_MESSAGE;
   begin
      Request.tag := (label => Layout.Retire_Request_Label, length => 4,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words := [Unsigned_64 (Object.Index), Unsigned_64 (Object.Generation), Object.Arena_ID, 1];
      Object.Stage := Awaiting_Retirement;
      if not Intel_GPU_Supervisor.Call_Once (Request, Step_Deadline (Object)) then
         Cancel (Object);
         return;
      end if;
      Object.Stage := Validate_Reply;
      if Request.tag /= (label => Layout.Retire_Request_Label, length => 4,
                         protocol => 0, ipc => <>, reserved => 0) or else
        Request.words /=
          [0, Layout.Allocation_Key (Object.Index, Object.Generation), Object.Arena_ID, 0]
      then Cancel (Object); return; end if;
      Records.Put (Object.Items, Object.Index,
        (Records.Get (Object.Items, Object.Index) with delta Backing => (Ready => False)));
      Records.Put (Object.Items, Object.Index,
        (Records.Get (Object.Items, Object.Index) with delta Attempted => False));
      Records.Put (Object.Items, Object.Index,
        (Records.Get (Object.Items, Object.Index) with delta Generation => Object.Generation + 1));
      Object.Active := False; Object.Broken := False; Object.Retiring := False;
      Object.Stage := Retired;
   end Exchange_Retire;

   procedure Start
     (Object : in out Pool; Index : Layout.Slot; Pages : Layout.Page_Count;
      Started : out Boolean) is
   begin
      Started := False;
      if Object.Active then return; end if;
      Object.Current := (Ready => False);
      if Object.Broken or else Index > Record_Capacity (Object) or else
        Records.Get (Object.Items, Index).Attempted then return; end if;
      Object.Stage := Owner_Check;
      if not Owner_Ready then
         Object.Broken := (for some I in 1 .. Records.Capacity (Object.Items) => Records.Get (Object.Items, I).Attempted);
         return;
      end if;
      Records.Put (Object.Items, Index,
        (Records.Get (Object.Items, Index) with delta Attempted => True));
      Object.Broken := True;
      Object.Index := Index; Object.Pages := Pages;
      Object.Generation := Records.Get (Object.Items, Index).Generation;
      Object.Retiring := False;
      Object.Fetching := False;
      Object.Started_At := CuBit.Monotonic.Milliseconds;
      Object.Previous := Object.Started_At;
      if Object.Started_At > Unsigned_64'Last - 30_000 then return; end if;
      Object.Stage := Submit_Request;
      Object.Active := True;
      Started := True;
   end Start;
   procedure Retire
     (Object : in out Pool; Index : Layout.Slot; Generation : Unsigned_32;
      All_References_Retired : Boolean; Started : out Boolean) is
   begin
      Started := False;
      if Object.Active or else Object.Broken or else not All_References_Retired or else
        Index > Record_Capacity (Object) or else
        not Records.Get (Object.Items, Index).Attempted or else not Records.Get (Object.Items, Index).Backing.Ready or else
        Generation = 0 or else Generation = Unsigned_32'Last or else
        Generation /= Records.Get (Object.Items, Index).Generation
      then return; end if;
      if not Owner_Ready then Cancel (Object); return; end if;
      Object.Current := (Ready => False);
      Object.Broken := True;
      Object.Index := Index; Object.Generation := Generation;
      Object.Retiring := True;
      Object.Fetching := False;
      Object.Started_At := CuBit.Monotonic.Milliseconds;
      Object.Previous := Object.Started_At;
      if Object.Started_At > Unsigned_64'Last - 30_000 then return; end if;
      Object.Stage := Awaiting_Retirement;
      Object.Active := True;
      Started := True;
   end Retire;
   procedure Tick (Object : in out Pool) is
      Now : Unsigned_64;
      State : Extent_Storage.View;
      OK : Boolean;
   begin
      if not Object.Active then return; end if;
      Now := CuBit.Monotonic.Milliseconds;
      if Now = Unsigned_64'Last or else Now < Object.Previous or else
        Now - Object.Started_At >= 30_000 or else not Owner_Ready
      then Cancel (Object); return; end if;
      Object.Previous := Now;
      if Object.Validating then Validate_Step (Object); return; end if;
      if Object.Initializing then Initialize_Step (Object); return; end if;
      if Object.Waiting_Metadata then
         State := Extent_Storage.Snapshot (Object.Extent_Metadata);
         case State.Phase is
            when Extent_Storage.Empty =>
               Extent_Storage.Open (Object.Extent_Metadata, Object.Metadata_Limit, OK);
               if not OK then Cancel (Object); end if;
            when Extent_Storage.Reserved | Extent_Storage.Ready =>
               if State.Published > Object.Metadata_Published then
                  Intel_GPU_Extent_Replies.Extend_Metadata
                    (Object.Assembly, State.Base, State.Published, OK);
                  if not OK then Cancel (Object); return; end if;
                  Object.Metadata_Published := State.Published;
                  if Object.Extent_Index < Intel_GPU_Extent_Replies.Metadata_Capacity (Object.Assembly) then
                     Object.Waiting_Metadata := False;
                     Exchange_Extent (Object);
                  end if;
               elsif State.Published >= Object.Metadata_Limit then
                  Cancel (Object);
               else
                  Extent_Storage.Request (Object.Extent_Metadata,
                    State.Published + Unsigned_64'Min
                      (Extent_Storage.Step_Bytes, Object.Metadata_Limit - State.Published), OK);
                  if not OK then Cancel (Object); end if;
               end if;
            when Extent_Storage.Growing =>
               Extent_Storage.Step (Object.Extent_Metadata);
            when Extent_Storage.Failed => Cancel (Object);
         end case;
         return;
      end if;
      if Object.Retiring then
         Exchange_Retire (Object);
      elsif Object.Fetching then
         Exchange_Extent (Object);
      else
         Exchange_Allocate (Object);
      end if;
   end Tick;
   function Acquire
     (Object : in out Pool; Index : Layout.Slot; Pages : Layout.Page_Count)
      return Replies.Backing is
      Started : Boolean;
   begin
      Start (Object, Index, Pages, Started);
      if not Started then return (Ready => False); end if;
      for Poll in 1 .. 30_000 loop
         Tick (Object);
         exit when not Pending (Object);
      end loop;
      if Pending (Object) then Cancel (Object); end if;
      return Result (Object);
   end Acquire;
end Intel_GPU_Buffer_Memory;
