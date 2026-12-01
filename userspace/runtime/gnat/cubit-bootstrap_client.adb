------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Bootstrap_Client - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with Bootstrap_ABI;
with Capability_ABI;
with Endpoint_ABI;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;

package body CuBit.Bootstrap_Client is

   package ABI renames Capability_ABI;
   package BA  renames Bootstrap_ABI;
   package EP  renames Endpoint_ABI;
   package KA  renames CuBit.Kernel_ABI;
   package KC  renames CuBit.Kernel_Calls;
   package ST  renames CuBit.Startup_Tables;

   type Entry_Array is array (1 .. ABI.Max_Message_Handles) of ABI.Derivation;
   type Arrived_Words is array (1 .. ABI.Max_Message_Handles) of Unsigned_64;

   type Transfer_List is record
      Header  : ABI.Transfer_Header := [others => 0];
      Entries : Entry_Array := [others => [others => 0]];
      Words   : Arrived_Words := [others => 0];
   end record;
   pragma Compile_Time_Error
     (Transfer_List'Size /= ABI.Transfer_List_Bytes * 8,
      "Bootstrap_Client Transfer_List layout differs from Capability_ABI");

   function Address_Word (A : System.Address) return Unsigned_64;
   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   Max_Deferred : constant := 8;
   type Raw_Message_Words is array (1 .. KA.Message_Bytes / 8) of Unsigned_64;
   type Start_Deferred_From_Array is array (1 .. Max_Deferred) of Unsigned_64;
   type Start_Deferred_Msg_Array is
     array (1 .. Max_Deferred, 1 .. KA.Message_Bytes / 8) of Unsigned_64;
   Start_Deferred_Count : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_bootstrap_deferred_count";
   Start_Deferred_From  : Start_Deferred_From_Array
   with Import, Convention => C, External_Name => "__cubit_bootstrap_deferred_from";
   Start_Deferred_Msgs  : Start_Deferred_Msg_Array
   with Import, Convention => C, External_Name => "__cubit_bootstrap_deferred_msgs";
   Start_Deferred_Next  : Natural := 0;

   Deferred_From  : array (1 .. Max_Deferred) of Unsigned_64 := [others => 0];
   Deferred_Words : array (1 .. Max_Deferred, 1 .. KA.Message_Bytes / 8) of Unsigned_64 :=
     [others => [others => 0]];
   Deferred_Head  : Positive range 1 .. Max_Deferred := 1;
   Deferred_Count : Natural range 0 .. Max_Deferred := 0;

   function Has_Deferred return Boolean is
     (Unsigned_64 (Start_Deferred_Next) < Start_Deferred_Count or else Deferred_Count > 0);

   procedure Pop_Deferred
     (Msg_Address : System.Address;
      From        : out Unsigned_64;
      Found       : out Boolean)
   is
      Dest : Raw_Message_Words with Import, Address => Msg_Address;
   begin
      if Unsigned_64 (Start_Deferred_Next) < Start_Deferred_Count
        and then Start_Deferred_Next < Max_Deferred
      then
         Start_Deferred_Next := Start_Deferred_Next + 1;
         From := Start_Deferred_From (Start_Deferred_Next);
         for K in Raw_Message_Words'Range loop
            Dest (K) := Start_Deferred_Msgs (Start_Deferred_Next, K);
         end loop;
         Found := True;
         return;
      end if;
      if Deferred_Count = 0 then
         From := 0;
         Found := False;
         return;
      end if;
      From := Deferred_From (Deferred_Head);
      for K in Raw_Message_Words'Range loop
         Dest (K) := Deferred_Words (Deferred_Head, K);
      end loop;
      Deferred_Head := (Deferred_Head mod Max_Deferred) + 1;
      Deferred_Count := Deferred_Count - 1;
      Found := True;
   end Pop_Deferred;

   procedure Exchange_Batch
     (Self_Recv  : Unsigned_64;
      First      : Boolean;
      Expected   : Positive;
      Start_Idx  : Positive;
      Received   : out Arrived_Words;
      OK         : out Boolean);
   procedure Exchange_Batch
     (Self_Recv  : Unsigned_64;
      First      : Boolean;
      Expected   : Positive;
      Start_Idx  : Positive;
      Received   : out Arrived_Words;
      OK         : out Boolean)
   is
      Req      : aliased KA.Message := (others => <>);
      Req_Raw  : Raw_Message_Words with Import, Address => Req'Address;
      Ack      : aliased KA.Message :=
        (Label => BA.Bootstrap_Label, Length => 0, others => <>);
      Raw      : aliased array (1 .. ABI.Transfer_List_Bytes / 8) of Unsigned_64;
      List     : Transfer_List with Import, Address => Raw'Address;
      Need_Ack : Boolean := not First;
      Result   : Unsigned_64;
      Count    : Unsigned_64;
   begin
      Received := [others => 0];
      OK := False;
      loop
         List.Header (ABI.Sent_Count) := 0;
         List.Header (ABI.Take_Capacity) := Unsigned_64 (Expected);
         List.Header (ABI.Take_Adopted_Pages) := 0;
         List.Header (ABI.Received_Count) := 0;
         Result := KC.Call
           (KA.Reply_Recv,
            (if Need_Ack then EP.Reply_Current else EP.No_Reply),
            (if Need_Ack then Address_Word (Ack'Address) else 0),
            0,
            Self_Recv,
            Address_Word (Req'Address),
            Address_Word (Raw'Address),
            EP.Forever);
         Need_Ack := False;
         if not EP.Received (Result) then
            return;
         end if;
         Count := List.Header (ABI.Received_Count);
         if Req.Label = BA.Bootstrap_Label and then Req.Authority = 0 then
            if Req.Length /= 2
              or else Req.Words (0) /= Unsigned_64 (Start_Idx)
              or else Req.Words (1) /= Unsigned_64 (Expected)
              or else Count /= Unsigned_64 (Expected)
            then
               return;
            end if;
            for K in 1 .. Expected loop
               Received (K) := List.Words (K);
            end loop;
            OK := True;
            return;
         end if;
         if Count = 0 and then Deferred_Count < Max_Deferred then
            declare
               Tail : constant Positive :=
                 ((Deferred_Head - 1 + Deferred_Count) mod Max_Deferred) + 1;
            begin
               Deferred_From (Tail) := Result;
               for K in Raw_Message_Words'Range loop
                  Deferred_Words (Tail, K) := Req_Raw (K);
               end loop;
               Deferred_Count := Deferred_Count + 1;
            end;
         end if;
      end loop;
   end Exchange_Batch;

   procedure Send_Final_Ack;
   procedure Send_Final_Ack is
      Ack    : aliased KA.Message :=
        (Label => BA.Bootstrap_Label, Length => 0, others => <>);
      Ignore : Unsigned_64;
   begin
      Ignore := KC.Call
        (KA.Reply_Recv, EP.Reply_Current, Address_Word (Ack'Address),
         0, 0, 0, 0, EP.Now);
   end Send_Final_Ack;

   procedure Receive_Words
     (Self_Recv : Unsigned_64;
      Words     : in out Word_Array;
      OK        : out Boolean)
   is
      Pending  : Natural := 0;
      Offset   : Natural := 0;
      Batch    : Natural;
      Arrived  : Arrived_Words;
      Batch_OK : Boolean;
   begin
      for I in Words'Range loop
         if BA.Is_Pending_Word (Words (I)) then
            declare
               Idx : constant Unsigned_64 := BA.Pending_Index (Words (I));
            begin
               if Idx = 0 or else Idx > Unsigned_64 (ST.Maximum_Entries) then
                  OK := False;
                  return;
               end if;
               if Natural (Idx) > Pending then
                  Pending := Natural (Idx);
               end if;
            end;
         end if;
      end loop;
      if Pending = 0 then
         OK := True;
         return;
      end if;
      if not ABI.Is_Handle_Word (Self_Recv) then
         OK := False;
         return;
      end if;
      while Offset < Pending loop
         Batch := Natural'Min (Pending - Offset, ABI.Max_Message_Handles);
         Exchange_Batch
           (Self_Recv => Self_Recv,
            First     => (Offset = 0),
            Expected  => Batch,
            Start_Idx => Offset + 1,
            Received  => Arrived,
            OK        => Batch_OK);
         if not Batch_OK then
            OK := False;
            return;
         end if;
         for I in Words'Range loop
            if BA.Is_Pending_Word (Words (I)) then
               declare
                  Idx : constant Unsigned_64 := BA.Pending_Index (Words (I));
               begin
                  if Idx >= Unsigned_64 (Offset + 1)
                    and then Idx <= Unsigned_64 (Offset + Batch)
                  then
                     Words (I) := Arrived (Natural (Idx) - Offset);
                  end if;
               end;
            end if;
         end loop;
         Offset := Offset + Batch;
      end loop;
      Send_Final_Ack;
      OK := True;
   end Receive_Words;

   --  Hybrid Ada+C (desktop.svc + Mesa) and Ada+Rust (config-storage.svc)
   --  binaries run both startup resolvers against the single bootstrap meeting.
   --  Keep the resolved-handle cache in cubit_start.S's .data.cubit_launch
   --  (survives BSS zeroing) so whichever runtime runs second patches its
   --  copy without blocking on Self_Recv again.
   type Resolved_Word_Array is array (1 .. ST.Maximum_Entries) of Unsigned_64;
   Cached_State : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_bootstrap_resolved_state";
   Cached_Count : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_bootstrap_resolved_count";
   Cached_Words : Resolved_Word_Array
   with Import, Convention => C, External_Name => "__cubit_bootstrap_resolved_words";

   State_Unset  : constant Unsigned_64 := 0;
   State_OK     : constant Unsigned_64 := 1;
   State_Failed : constant Unsigned_64 := 2;

   function Resolved_Handle (Pending_Word : Unsigned_64) return Unsigned_64 is
   begin
      if Cached_State /= State_OK
        or else not BA.Is_Pending_Word (Pending_Word)
      then
         return 0;
      end if;
      declare
         Idx : constant Unsigned_64 := BA.Pending_Index (Pending_Word);
      begin
         if Idx in 1 .. Cached_Count and then Idx <= Unsigned_64 (ST.Maximum_Entries) then
            return Cached_Words (Natural (Idx));
         end if;
         return 0;
      end;
   end Resolved_Handle;

   procedure Receive_Table
     (Self_Recv : Unsigned_64;
      T         : in out CuBit.Startup_Tables.Table;
      OK        : out Boolean)
   is
      use type ST.Entry_State;
      Pending  : Natural := 0;
      Offset   : Natural := 0;
      Limit    : constant Positive :=
        BA.Max_Batch_Handles (Unsigned_64 (ST.Effective_Limit (T.Limit)));
      Batch    : Natural;
      Arrived  : Arrived_Words;
      Batch_OK : Boolean;
   begin
      for I in 1 .. T.Count loop
         if T.Entries (I).State = ST.Granted
           and then BA.Is_Pending_Word (T.Entries (I).Handle)
         then
            declare
               Idx : constant Unsigned_64 := BA.Pending_Index (T.Entries (I).Handle);
            begin
               if Idx = 0 or else Idx > Unsigned_64 (ST.Maximum_Entries) then
                  OK := False;
                  return;
               end if;
               if Natural (Idx) > Pending then
                  Pending := Natural (Idx);
               end if;
            end;
         end if;
      end loop;
      if Pending = 0 then
         OK := True;
         return;
      end if;
      if Cached_State /= State_Unset then
         if Cached_State /= State_OK or else Unsigned_64 (Pending) > Cached_Count then
            OK := False;
            return;
         end if;
         for I in 1 .. T.Count loop
            if T.Entries (I).State = ST.Granted
              and then BA.Is_Pending_Word (T.Entries (I).Handle)
            then
               T.Entries (I).Handle :=
                 Cached_Words (Natural (BA.Pending_Index (T.Entries (I).Handle)));
            end if;
         end loop;
         OK := True;
         return;
      end if;
      if not ABI.Is_Handle_Word (Self_Recv) then
         OK := False;
         return;
      end if;
      while Offset < Pending loop
         Batch := Natural'Min (Pending - Offset, Limit);
         Exchange_Batch
           (Self_Recv => Self_Recv,
            First     => (Offset = 0),
            Expected  => Batch,
            Start_Idx => Offset + 1,
            Received  => Arrived,
            OK        => Batch_OK);
         if not Batch_OK then
            Cached_State := State_Failed;
            OK := False;
            return;
         end if;
         for K in 1 .. Batch loop
            Cached_Words (Offset + K) := Arrived (K);
         end loop;
         for I in 1 .. T.Count loop
            if T.Entries (I).State = ST.Granted
              and then BA.Is_Pending_Word (T.Entries (I).Handle)
            then
               declare
                  Idx : constant Unsigned_64 := BA.Pending_Index (T.Entries (I).Handle);
               begin
                  if Idx >= Unsigned_64 (Offset + 1)
                    and then Idx <= Unsigned_64 (Offset + Batch)
                  then
                     T.Entries (I).Handle := Arrived (Natural (Idx) - Offset);
                  end if;
               end;
            end if;
         end loop;
         Offset := Offset + Batch;
      end loop;
      Send_Final_Ack;
      Cached_Count := Unsigned_64 (Pending);
      Cached_State := State_OK;
      OK := True;
   end Receive_Table;

end CuBit.Bootstrap_Client;
