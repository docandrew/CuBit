pragma Ada_2022;
with CuBit.Handles;
with Interfaces; use Interfaces;
with CuBit.Memory_Loans;
with CuBit.Metric_Records;
with CuBit.Metric_Protocol;
with CuBit.Metric_Batches;

--  Native metrics.svc client adapter, not part of the portable SPARK proof
--  (the batching state machine it drives is proved). Keep these limited
--  objects alive while connected: their aligned pages back grants. Calls on
--  each object are serialized by the owning event loop.
package CuBit.Metric_Pages is
   package Records renames CuBit.Metric_Records;
   package Protocol renames CuBit.Metric_Protocol;

   --  The metrics service endpoint comes from the program's startup table
   --  (its manifest's metrics binding); Bind it before the first Put.
   type Publisher is limited private;
   procedure Bind (Item : in out Publisher; Target : CuBit.Handles.Endpoint);

   --  Appends to the filling page: no IPC, syscall or allocation. A full or
   --  busy page drops the record and counts it (reported in the next batch).
   procedure Put
     (Item : in out Publisher; Value : Records.Metric_Record;
      Accepted : out Boolean)
     with Pre => Records.Valid (Value);
   --  True when Put would accept a record now; producers that prefer
   --  flushing to dropping check this first.
   function Has_Room (Item : Publisher) return Boolean;
   --  Four raw trace fragments are accepted together or refused together.
   --  No IPC or allocation; disabled publishers count them as rejected.
   function Has_Group_Room (Item : Publisher) return Boolean;
   procedure Put_Group
     (Item : in out Publisher; Values : Records.Trace_Group;
      Accepted : out Boolean)
     with Pre => Records.Valid_Group (Values);
   --  Seals the filling page and delivers it synchronously. Returns without
   --  sending when the page is empty or no page is free.
   procedure Flush
     (Item : in out Publisher; Submitted : out Boolean;
      Accepted_Count : out Unsigned_64);
   function Dropped (Item : Publisher) return Unsigned_64;
   --  Records the service rejected (malformed or undeclared) or failed
   --  batches. Disabled publishers drop everything; no automatic retry.
   function Rejected (Item : Publisher) return Unsigned_64;
   function Disabled (Item : Publisher) return Boolean;
   --  Terminal: revoke both grants; Done once both retired and no batch is
   --  in flight. Keep the object alive and forward completions until Done.
   procedure Disconnect (Item : in out Publisher; Done : out Boolean);

   --  Interactive, synchronous query; never use on latency-sensitive paths.
   type Observer is limited private;
   procedure Bind (Item : in out Observer; Target : CuBit.Handles.Endpoint);
   procedure Query
     (Item : in out Observer; Cursor : Unsigned_64;
      Rows : out Protocol.Summary_Page; Written : out Protocol.Row_Count;
      Next : out Unsigned_64; Result : out Protocol.Status);
private
   type Buffer_Array is array (CuBit.Metric_Batches.Page_Id)
     of CuBit.Memory_Loans.Buffer;
   type Publisher is limited record
      Slot : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Pages : CuBit.Metric_Batches.Page_Pair :=
        [others => [others => 0]];
      State : CuBit.Metric_Batches.Builder;
      Bufs : Buffer_Array := [others => CuBit.Memory_Loans.Empty_Buffer];
      Refused : Unsigned_64 := 0;
      Off : Boolean := False;
   end record;

   type Observer is limited record
      Slot : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   end record;
end CuBit.Metric_Pages;
