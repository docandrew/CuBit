------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Control-Plane Wire Envelopes
--
--  Bounded, pointer-free request and reply envelopes for local IPC over
--  CuBit.Request_Channels using native CCL.Objects.Image payloads (no CBOR on
--  local IPC; CBOR lives strictly at remote/network/storage edges via
--  CCL.Objects.Persistence).
--
--  Op 0      : DESCRIBE -- returns badge- and Trust-Domain-filtered pure-CCL
--              Endpoint descriptor text in Reply.Text_Result.
--  Op 1..16  : INVOKE   -- executes one typed operation with native scalar,
--              text, or schema-validated CCL.Objects.Image argument/result.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Host_Values;
with CCL.Objects;
with CuBit.Failures;

package CCL.IPC.Wire with
   SPARK_Mode => On
is
   OP_DESCRIBE : constant Unsigned_16 := 0;

   type Payload_Kind is
     (None_Payload,
      Integer_Payload,
      Boolean_Payload,
      Text_Payload,
      Object_Payload);

   subtype Wire_Text_Length is Natural range 0 .. CCL.Host_Values.Maximum_Text_Length;

   type Request_Envelope is record
      Op             : Unsigned_16 := OP_DESCRIBE;
      Arg_Kind       : Payload_Kind := None_Payload;
      Arg_Schema     : CCL.Objects.Schema_Key := CCL.Objects.No_Schema;
      Integer_Arg    : Integer_64 := 0;
      Boolean_Arg    : Boolean := False;
      Text_Length    : Wire_Text_Length := 0;
      Text_Arg       : String (1 .. CCL.Host_Values.Maximum_Text_Length) := [others => ' '];
      Object_Arg     : CCL.Objects.Image;
   end record;

   type Reply_Status is
     (Reply_Ok,
      Reply_Failed,
      Reply_Access_Denied,
      Reply_Invalid_Request,
      Reply_Schema_Mismatch,
      Reply_Unsupported_Op);

   type Reply_Envelope is record
      Status          : Reply_Status := Reply_Failed;
      Result_Kind     : Payload_Kind := None_Payload;
      Result_Schema   : CCL.Objects.Schema_Key := CCL.Objects.No_Schema;
      Integer_Result  : Integer_64 := 0;
      Boolean_Result  : Boolean := False;
      Text_Length     : Descriptor_Length := 0;
      Text_Result     : String (1 .. MAX_DESCRIPTOR_BYTES) := [others => ' '];
      Object_Result   : CCL.Objects.Image;
      Failure         : CuBit.Failures.Failure := (others => <>);
   end record;

   --  Shared CAP_MEMORY loan buffer size (CuBit.Memory_Loans) carrying one
   --  Request_Envelope in and one Reply_Envelope out.
   Loan_Pages : constant := 8;
   Loan_Bytes : constant := Loan_Pages * 4_096;
   pragma Compile_Time_Error
     (Request_Envelope'Size / 8 > Loan_Bytes, "Request_Envelope exceeds Loan_Bytes");
   pragma Compile_Time_Error
     (Reply_Envelope'Size / 8 > Loan_Bytes, "Reply_Envelope exceeds Loan_Bytes");

   function Describe_Request return Request_Envelope is
     ((Op => OP_DESCRIBE, others => <>));

   function Access_Denied_Reply (Detail : String := "trust domain or badge denied")
     return Reply_Envelope;

   function Invalid_Request_Reply (Detail : String := "invalid ipc request")
     return Reply_Envelope;

   function Schema_Mismatch_Reply (Detail : String := "schema contract mismatch")
     return Reply_Envelope;

   function Unsupported_Op_Reply (Detail : String := "unsupported operation")
     return Reply_Envelope;

   function Failed_Reply (Item : CuBit.Failures.Failure) return Reply_Envelope is
     ((Status => Reply_Failed, Failure => Item, others => <>));

   function Ok_Integer_Reply (Value : Integer_64) return Reply_Envelope is
     ((Status => Reply_Ok, Result_Kind => Integer_Payload, Integer_Result => Value,
       others => <>));

   function Ok_Boolean_Reply (Value : Boolean) return Reply_Envelope is
     ((Status => Reply_Ok, Result_Kind => Boolean_Payload, Boolean_Result => Value,
       others => <>));

   function Ok_Text_Reply (Value : String) return Reply_Envelope
   with Pre => Value'Length <= MAX_DESCRIPTOR_BYTES;

   function Ok_Object_Reply
     (Object : CCL.Objects.Image; Schema : CCL.Objects.Schema_Key) return Reply_Envelope is
     ((Status => Reply_Ok, Result_Kind => Object_Payload,
       Result_Schema => Schema, Object_Result => Object, others => <>));

   function Host_Kind_Of (Kind : Payload_Kind) return CCL.Host_Values.Value_Kind is
     (case Kind is
         when None_Payload | Integer_Payload => CCL.Host_Values.Integer_Value,
         when Boolean_Payload                => CCL.Host_Values.Boolean_Value,
         when Text_Payload                   => CCL.Host_Values.Text_Value,
         when Object_Payload                 => CCL.Host_Values.Object_Value);

   function Payload_Kind_Of (Kind : CCL.Host_Values.Value_Kind) return Payload_Kind is
     (case Kind is
         when CCL.Host_Values.Integer_Value => Integer_Payload,
         when CCL.Host_Values.Boolean_Value => Boolean_Payload,
         when CCL.Host_Values.Text_Value    => Text_Payload,
         when CCL.Host_Values.Object_Value  => Object_Payload,
         when others                        => None_Payload);

   --  Marshal a CCL.Host_Values argument into a Request_Envelope.
   procedure Build_Invoke_Request
     (Op         : Op_Ordinal;
      Has_Param  : Boolean;
      Expected   : Payload_Kind;
      Schema     : CCL.Objects.Schema_Key;
      Argument   : CCL.Host_Values.Value;
      Request    : out Request_Envelope;
      Ok         : out Boolean);

   --  Convert a validated Reply_Envelope into a CCL.Host_Values.Value.
   procedure Extract_Reply_Value
     (Reply         : Reply_Envelope;
      Expected_Kind : Payload_Kind;
      Text_Limit    : CCL.Host_Values.Text_Length;
      Contract      : CCL.Objects.Binding;
      Value         : out CCL.Host_Values.Value;
      Failure       : out CuBit.Failures.Failure;
      Succeeded     : out Boolean)
   with Pre => not Value'Constrained;

end CCL.IPC.Wire;
