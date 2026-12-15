pragma Ada_2022;
with CCL.Objects.Holders;

package body CCL.IPC.Wire with
   SPARK_Mode => On
is
   use type CCL.Host_Values.Value_Kind;
   use type CuBit.Failures.Reason;

   function Make_Error_Reply
     (Status : Reply_Status;
      Why    : CuBit.Failures.Reason;
      Detail : String) return Reply_Envelope
   is
      Result : Reply_Envelope := (Status => Status, others => <>);
   begin
      Result.Failure := CuBit.Failures.Failed (Why => Why, Detail => Detail);
      return Result;
   end Make_Error_Reply;

   function Access_Denied_Reply (Detail : String := "trust domain or badge denied")
     return Reply_Envelope is
     (Make_Error_Reply (Reply_Access_Denied, CuBit.Failures.Refused, Detail));

   function Invalid_Request_Reply (Detail : String := "invalid ipc request")
     return Reply_Envelope is
     (Make_Error_Reply (Reply_Invalid_Request, CuBit.Failures.Invalid_Argument, Detail));

   function Schema_Mismatch_Reply (Detail : String := "schema contract mismatch")
     return Reply_Envelope is
     (Make_Error_Reply (Reply_Schema_Mismatch, CuBit.Failures.Invalid_Argument, Detail));

   function Unsupported_Op_Reply (Detail : String := "unsupported operation")
     return Reply_Envelope is
     (Make_Error_Reply (Reply_Unsupported_Op, CuBit.Failures.Not_Found, Detail));

   function Ok_Text_Reply (Value : String) return Reply_Envelope is
      Result : Reply_Envelope :=
        (Status => Reply_Ok, Result_Kind => Text_Payload,
         Text_Length => Value'Length, others => <>);
   begin
      if Value'Length > 0 then
         Result.Text_Result (1 .. Value'Length) := Value;
      end if;
      return Result;
   end Ok_Text_Reply;

   procedure Build_Invoke_Request
     (Op        : Op_Ordinal;
      Has_Param : Boolean;
      Expected  : Payload_Kind;
      Schema    : CCL.Objects.Schema_Key;
      Argument  : CCL.Host_Values.Value;
      Request   : out Request_Envelope;
      Ok        : out Boolean)
   is
   begin
      Request := (Op => Op, Arg_Kind => None_Payload, others => <>);
      Ok := False;
      if not Has_Param then
         Request.Arg_Kind := None_Payload;
         Ok := True;
         return;
      end if;

      case Expected is
         when None_Payload =>
            Request.Arg_Kind := None_Payload;
            Ok := True;
         when Integer_Payload =>
            if Argument.Kind = CCL.Host_Values.Integer_Value then
               Request.Arg_Kind := Integer_Payload;
               Request.Integer_Arg := Argument.Integer;
               Ok := True;
            end if;
         when Boolean_Payload =>
            if Argument.Kind = CCL.Host_Values.Boolean_Value then
               Request.Arg_Kind := Boolean_Payload;
               Request.Boolean_Arg := Argument.Boolean;
               Ok := True;
            end if;
         when Text_Payload =>
            if Argument.Kind = CCL.Host_Values.Text_Value then
               Request.Arg_Kind := Text_Payload;
               Request.Text_Length := Argument.Content.Length;
               if Argument.Content.Length > 0 then
                  Request.Text_Arg (1 .. Argument.Content.Length) :=
                    Argument.Content.Data (1 .. Argument.Content.Length);
               end if;
               Ok := True;
            end if;
         when Object_Payload =>
            if Argument.Kind = CCL.Host_Values.Object_Value
              and then Schema /= CCL.Objects.No_Schema
              and then CCL.Objects.Holders.Fits_Page (Argument.Object)
            then
               declare
                  Page : constant CCL.Objects.Image :=
                    CCL.Objects.Holders.Page (Argument.Object);
               begin
                  if Page.Schema = Schema then
                     Request.Arg_Kind := Object_Payload;
                     Request.Arg_Schema := Schema;
                     Request.Object_Arg := Page;
                     Ok := True;
                  end if;
               end;
            end if;
      end case;
   end Build_Invoke_Request;

   procedure Extract_Reply_Value
     (Reply         : Reply_Envelope;
      Expected_Kind : Payload_Kind;
      Text_Limit    : CCL.Host_Values.Text_Length;
      Contract      : CCL.Objects.Binding;
      Value         : out CCL.Host_Values.Value;
      Failure       : out CuBit.Failures.Failure;
      Succeeded     : out Boolean)
   is
   begin
      Value := (others => <>);
      Failure := (others => <>);
      Succeeded := False;

      if Reply.Status /= Reply_Ok then
         Failure := Reply.Failure;
         if Failure.Why = CuBit.Failures.Unspecified then
            Failure := CuBit.Failures.Failed (CuBit.Failures.Refused, "ipc call refused");
         end if;
         return;
      end if;

      if Reply.Result_Kind /= Expected_Kind then
         Failure := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "ipc reply kind mismatch");
         return;
      end if;

      case Expected_Kind is
         when None_Payload =>
            Value := CCL.Host_Values.Integer_Constant (0);
            Succeeded := True;
         when Integer_Payload =>
            Value := CCL.Host_Values.Integer_Constant (Reply.Integer_Result);
            Succeeded := True;
         when Boolean_Payload =>
            Value := CCL.Host_Values.Boolean_Constant (Reply.Boolean_Result);
            Succeeded := True;
         when Text_Payload =>
            if Reply.Text_Length <= Text_Limit
              and then Reply.Text_Length <= CCL.Host_Values.Maximum_Text_Length
            then
               declare
                  Txt : CCL.Host_Values.Text;
                  Copied : Boolean;
               begin
                  CCL.Host_Values.Copy_Text
                    (Reply.Text_Result (1 .. Reply.Text_Length), Txt, Copied);
                  if Copied then
                     Value := CCL.Host_Values.Text_Constant (Txt);
                     Succeeded := True;
                  else
                     Failure := CuBit.Failures.Failed
                       (CuBit.Failures.Invalid_Argument, "ipc reply text copy failed");
                  end if;
               end;
            else
               Failure := CuBit.Failures.Failed
                 (CuBit.Failures.Invalid_Argument, "ipc reply text exceeds contract");
            end if;
         when Object_Payload =>
            if not CCL.Objects.Is_Bound (Contract) then
               Failure := CuBit.Failures.Failed
                 (CuBit.Failures.Invalid_Argument, "missing local schema contract");
            elsif Reply.Result_Schema /= CCL.Objects.Identity (Contract) then
               Failure := CuBit.Failures.Failed
                 (CuBit.Failures.Invalid_Argument, "ipc reply schema key mismatch");
            elsif not CCL.Objects.Validate (Reply.Object_Result, Contract) then
               Failure := CuBit.Failures.Failed
                 (CuBit.Failures.Invalid_Argument, "ipc reply object failed validation");
            else
               Value := CCL.Host_Values.Object_Constant (Reply.Object_Result);
               Succeeded := True;
            end if;
      end case;
   end Extract_Reply_Value;
end CCL.IPC.Wire;
