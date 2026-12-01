with Interfaces;
with CCL.Objects;
with CuBit.Memory_Loans;
with Config_Worker_Protocol;
with CCL.Objects.Schemas;
with Config_Schema_Protocol;
with CuBit.Handles;

--  Synchronous channel to an authorized worker.
--  Keep this limited object alive at a stable address until Retire confirms
--  grant retirement. No request may overlap an unconsumed result.
package Config_Worker_Channel is
   type Phase is (Fresh, Ready, Result_Ready, Failed, Retired);
   type Submission is (Submitted, Busy, Invalid_Request, Unavailable, Not_Submitted);
   type Channel is limited private;
   Loan_Bytes_Count : constant := Config_Schema_Protocol.Frame_Bytes;
   function Status (Object : Channel) return Phase;
   procedure Initialize
     (Object : in out Channel; Endpoint : CuBit.Handles.Endpoint;
      Success : out Boolean);

   procedure Submit
     (Object : in out Channel; Request : Config_Worker_Protocol.Frame;
      Contract : CCL.Objects.Binding; Result : out Submission);
   procedure Provision
     (Object : in out Channel; Contract : CCL.Objects.Binding;
      Token : Interfaces.Unsigned_64; Result : out Submission);
   procedure Submit_Type
     (Object : in out Channel; Request : Config_Schema_Protocol.Frame; Result : out Submission);
   procedure Take_Type_Result
     (Object : in out Channel; Response : out Config_Schema_Protocol.Frame; Valid, Taken : out Boolean);

   --  Valid=False means uncertain transport/invalid output: recover, don't
   --  retry a commit blindly. A valid Uncertain/Load_Failed frame also retires
   --  this channel from further submissions once the result is consumed.
   procedure Take_Result
     (Object : in out Channel; Response : out Config_Worker_Protocol.Frame;
      Valid, Taken : out Boolean);
   procedure Take_Provision_Result (Object : in out Channel; Valid, Taken : out Boolean);
   --  Terminal.
   --  A successful revoke alone is NOT proof that the buffer can be reclaimed.
   procedure Retire (Object : in out Channel; Confirmed : out Boolean);
private
   type Operation_Kind is (Data_Exchange, Schema_Provision, Type_Exchange);
   type Channel is limited record
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Original, Response : Config_Worker_Protocol.Frame;
      Type_Original, Type_Response : Config_Schema_Protocol.Frame;
      Contract : CCL.Objects.Binding;
      Current : Phase := Fresh;
      Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Has_Loan : Boolean := False;
      Valid_Response, Poisoned : Boolean := False;
      Last_Token : Interfaces.Unsigned_64 := 0;
      Active_Operation : Operation_Kind := Data_Exchange;
   end record;
end Config_Worker_Channel;
