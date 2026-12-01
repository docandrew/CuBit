with Interfaces; use Interfaces;
with CuBit.Memory_Loans;

--  Synchronous filesystem channel. No borrowed buffer is retained:
--  submissions copy into this object's CAP_MEMORY loan buffer.
with CuBit.Handles;
package Storage_Channel is
   Transfer_Bytes : constant := 64 * 1024;
   type Operation is
     (Open_Existing, Open_Create, Close, Read_Data, Write_Data,
      Size, Resize, Flush);
   for Operation use
     (Open_Existing => 0, Open_Create => 1, Close => 2, Read_Data => 3,
      Write_Data => 4, Size => 5, Resize => 6, Flush => 7);

   type Phase is (Fresh, Ready, Result_Ready, Failed, Retired);
   type Submission is (Submitted, Busy, Invalid_Request, Unavailable, Not_Submitted);
   type Transfer_Buffer is new String with Alignment => 4096;
   type Channel is limited private;

   function Status (Object : Channel) return Phase;
   procedure Initialize
     (Object : in out Channel; Endpoint : CuBit.Handles.Endpoint;
      Success : out Boolean);

   procedure Submit
     (Object : in out Channel; Op : Operation; Handle, Position : Unsigned_64;
      Input : String; Read_Length : Natural; Result : out Submission);

   --  Trusted in-process payload producer, called only after admission and
   --  before submission. Fill every byte; never retain the view, reenter this
   --  channel, or perform IPC. The callback writes directly into the owned loan.
   generic
      with procedure Fill (Buffer : out Transfer_Buffer);
   procedure Submit_With_Payload
     (Object : in out Channel; Op : Operation; Handle, Position : Unsigned_64;
      Input_Length, Read_Length : Natural; Result : out Submission);

   --  Read data stays owned until taken. A too-small output leaves the result
   --  pending so the caller can supply a sufficient buffer. Non-read results
   --  accept a null string. No output bytes are touched on operation failure.
   procedure Take_Result
     (Object : in out Channel; Output : in out String;
      Code : out Unsigned_32; Value : out Unsigned_64; Taken : out Boolean);

   --  Terminal. Never reclaim the object before Retirement_Confirmed is true.
   --  May be called again to confirm a previously pending retirement.
   procedure Retire (Object : in out Channel; Retirement_Confirmed : out Boolean);

private
   type Channel is limited record
      Loan : CuBit.Memory_Loans.Buffer;
      Current : Phase := Fresh;
      Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Has_Grant : Boolean := False;
      Poisoned : Boolean := False;
      Pending_Operation : Operation := Close;
      Length : Natural range 0 .. Transfer_Bytes := 0;
      Reply_Code : Unsigned_32 := 0;
      Reply_Value : Unsigned_64 := 0;
   end record;
end Storage_Channel;
