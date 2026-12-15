pragma Ada_2022;

package body CCL.IPC.Server with
   SPARK_Mode => On
is
   use type Wire.Payload_Kind;
   use type Wire.Reply_Status;

   procedure Initialize
     (S      : out Instance;
      Policy : Admission_Mode := Capability_Scoped)
   is
   begin
      S := (Policy      => Policy,
            Trust_Table => (others => <>),
            Role_Total  => 0,
            Roles       => [others => <>]);
   end Initialize;

   procedure Add_Role
     (S               : in out Instance;
      Badge           : Unsigned_64;
      Tier            : Role_Tier;
      Descriptor_Text : String;
      Role            : out Role_Index;
      Added           : out Boolean)
   is
   begin
      Role := 0;
      Added := False;
      if Badge = 0
        or else Is_Splice_Badge (Badge)
        or else S.Role_Total = MAX_ROLES
        or else Descriptor_Text'Length = 0
        or else Descriptor_Text'Length > MAX_DESCRIPTOR_BYTES
      then
         return;
      end if;

      for I in Role_Index loop
         pragma Loop_Invariant (Valid_Server (S));
         if I < S.Role_Total and then S.Roles (I).Badge = Badge then
            return;
         end if;
      end loop;

      Role := S.Role_Total;
      S.Roles (Role) :=
        (Active            => True,
         Badge             => Badge,
         Tier              => Tier,
         Descriptor_Len    => Descriptor_Text'Length,
         Descriptor_Text   => [others => ' '],
         Op_Total          => 0,
         Operations        => [others => <>],
         Port_Total        => 0,
         Ports             => [others => <>]);
      S.Roles (Role).Descriptor_Text (1 .. Descriptor_Text'Length) := Descriptor_Text;
      S.Role_Total := S.Role_Total + 1;
      Added := True;
   end Add_Role;

   procedure Add_Operation
     (S        : in out Instance;
      Role     : Role_Index;
      Contract : Op_Contract;
      Ordinal  : out Op_Ordinal;
      Added    : out Boolean)
   is
      Item : Op_Contract := Contract;
   begin
      Ordinal := 1;
      Added := False;
      if S.Roles (Role).Op_Total = MAX_OPS_PER_ENDPOINT then
         return;
      end if;
      if Item.Has_Param and then Item.Arg_Kind = Wire.Object_Payload
        and then not CCL.Objects.Is_Bound (Item.Arg_Binding)
      then
         return;
      end if;
      if Item.Result_Kind = Wire.Object_Payload
        and then not CCL.Objects.Is_Bound (Item.Result_Binding)
      then
         return;
      end if;
      Item.Defined := True;
      S.Roles (Role).Op_Total := S.Roles (Role).Op_Total + 1;
      Ordinal := Op_Ordinal (S.Roles (Role).Op_Total);
      S.Roles (Role).Operations (Ordinal) := Item;
      Added := True;
   end Add_Operation;

   procedure Add_Port
     (S     : in out Instance;
      Role  : Role_Index;
      Port  : Port_Contract;
      Added : out Boolean)
   is
   begin
      Added := False;
      if not Valid_Port (Port) or else S.Roles (Role).Port_Total = MAX_PORTS_PER_ENDPOINT then
         return;
      end if;
      S.Roles (Role).Port_Total := S.Roles (Role).Port_Total + 1;
      S.Roles (Role).Ports (S.Roles (Role).Port_Total) := Port;
      Added := True;
   end Add_Port;

   procedure Set_Domain_Ceiling
     (S      : in out Instance;
      Domain : Domain_Identity;
      Limit  : Role_Ceiling;
      OK     : out Boolean)
   is
      use type Domains.Update_Result;
      Res : Domains.Update_Result;
   begin
      Domains.Set_Ceiling (S.Trust_Table, Domain, Limit, Res);
      OK := Res in Domains.Inserted | Domains.Updated;
   end Set_Domain_Ceiling;

   procedure Freeze_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      OK     : out Boolean)
   is
      use type Domains.Update_Result;
      Res : Domains.Update_Result;
   begin
      Domains.Freeze (S.Trust_Table, Domain, Res);
      OK := Res in Domains.Inserted | Domains.Updated;
   end Freeze_Domain;

   procedure Unfreeze_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      Found  : out Boolean)
   is
   begin
      Domains.Unfreeze (S.Trust_Table, Domain, Found);
   end Unfreeze_Domain;

   procedure Revoke_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      Found  : out Boolean;
      Prior  : out Role_Ceiling)
   is
   begin
      Domains.Revoke (S.Trust_Table, Domain, Found, Prior);
   end Revoke_Domain;

   procedure Check_Admission
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Role          : out Role_Index;
      Vetted        : out Domains.Vetted_Caller;
      Allowed       : out Boolean)
   is
      Candidate : Domains.Vetted_Caller;
      Found     : Boolean := False;
      Matched   : Role_Index := 0;
   begin
      Role := 0;
      Allowed := False;
      --  Start Vetted un-admitted so every denial path leaves Is_Admitted = False.
      Domains.Admit (S.Trust_Table, No_Domain, Vetted);

      if Caller_Badge = 0
        or else Is_Splice_Badge (Caller_Badge)
        or else Caller_Domain = No_Domain
      then
         return;
      end if;

      if Domains.Is_Frozen (S.Trust_Table, Caller_Domain) then
         return;
      end if;

      for I in Role_Index loop
         pragma Loop_Invariant
           (if Found then Matched < S.Role_Total
              and then S.Roles (Matched).Active
              and then S.Roles (Matched).Badge = Caller_Badge);
         if I < S.Role_Total
           and then S.Roles (I).Active
           and then S.Roles (I).Badge = Caller_Badge
         then
            Matched := I;
            Found := True;
            exit;
         end if;
      end loop;

      if not Found then
         return;
      end if;

      Domains.Admit (S.Trust_Table, Caller_Domain, Candidate);
      if Domains.Is_Admitted (Candidate) then
         if Domains.Is_System (Candidate) then
            Role := Matched;
            Vetted := Candidate;
            Allowed := True;
         elsif Ceiling_Allows
                 (Domains.Ceiling_Of (Candidate), S.Roles (Matched).Tier, Matched)
         then
            Role := Matched;
            Vetted := Candidate;
            Allowed := True;
         end if;
      elsif S.Policy = Capability_Scoped
        and then not Domains.Is_Configured (S.Trust_Table, Caller_Domain)
        and then (Domains.Is_System_Domain (Caller_Domain)
                  or else S.Roles (Matched).Tier /= TCB_Hardware)
      then
         Role := Matched;
         Allowed := True;
      end if;
   end Check_Admission;

   procedure Validate_Splice_Control
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Allowed       : out Boolean)
   is
      Role   : Role_Index;
      Vetted : Domains.Vetted_Caller;
   begin
      Check_Admission (S, Caller_Domain, Caller_Badge, Role, Vetted, Allowed);
   end Validate_Splice_Control;

   procedure Validate_Splice_Attach
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Generation    : Unsigned_64;
      Allowed       : out Boolean)
   is
   begin
      Allowed :=
        Caller_Domain /= No_Domain
        and then not Domains.Is_Frozen (S.Trust_Table, Caller_Domain)
        and then Generation /= 0
        and then Caller_Badge = Splice_Badge_For (Generation);
   end Validate_Splice_Attach;

   procedure Handle_Describe
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Reply         : out Wire.Reply_Envelope)
   is
      Role    : Role_Index;
      Vetted  : Domains.Vetted_Caller;
      Allowed : Boolean;
      Len     : Descriptor_Length;
   begin
      Check_Admission (S, Caller_Domain, Caller_Badge, Role, Vetted, Allowed);
      if not Allowed then
         Reply := Wire.Access_Denied_Reply ("describe denied by trust domain or badge");
         return;
      end if;
      Len := S.Roles (Role).Descriptor_Len;
      Reply := Wire.Ok_Text_Reply (S.Roles (Role).Descriptor_Text (1 .. Len));
   end Handle_Describe;

   procedure Validate_Invoke
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Request       : Wire.Request_Envelope;
      Role          : out Role_Index;
      Ordinal       : out Op_Ordinal;
      Error_Reply   : out Wire.Reply_Envelope;
      Allowed       : out Boolean)
   is
      Vetted   : Domains.Vetted_Caller;
      Admitted : Boolean;
   begin
      Ordinal := 1;
      Error_Reply := (others => <>);
      Allowed := False;

      Check_Admission (S, Caller_Domain, Caller_Badge, Role, Vetted, Admitted);
      if not Admitted then
         Error_Reply := Wire.Access_Denied_Reply ("invoke denied by trust domain or badge");
         return;
      end if;

      if Request.Op = Wire.OP_DESCRIBE
        or else Natural (Request.Op) > S.Roles (Role).Op_Total
      then
         Error_Reply := Wire.Unsupported_Op_Reply ("operation not present in role");
         return;
      end if;

      Ordinal := Op_Ordinal (Request.Op);
      declare
         C : constant Op_Contract := S.Roles (Role).Operations (Ordinal);
      begin
         if not C.Defined then
            Error_Reply := Wire.Unsupported_Op_Reply ("operation contract inactive");
            return;
         end if;

         if not C.Has_Param then
            if Request.Arg_Kind /= Wire.None_Payload then
               Error_Reply := Wire.Invalid_Request_Reply ("unexpected argument for 0-arg op");
               return;
            end if;
            Allowed := True;
            return;
         end if;

         if Request.Arg_Kind /= C.Arg_Kind then
            Error_Reply := Wire.Invalid_Request_Reply ("argument payload kind mismatch");
            return;
         end if;

         case C.Arg_Kind is
            when Wire.None_Payload | Wire.Integer_Payload | Wire.Boolean_Payload =>
               Allowed := True;
            when Wire.Text_Payload =>
               if Request.Text_Length <= C.Arg_Text_Limit then
                  Allowed := True;
               else
                  Error_Reply := Wire.Invalid_Request_Reply ("argument text exceeds limit");
               end if;
            when Wire.Object_Payload =>
               if not CCL.Objects.Is_Bound (C.Arg_Binding) then
                  Error_Reply := Wire.Schema_Mismatch_Reply ("server missing arg binding");
               elsif Request.Arg_Schema /= CCL.Objects.Identity (C.Arg_Binding) then
                  Error_Reply := Wire.Schema_Mismatch_Reply ("argument schema key mismatch");
               elsif not CCL.Objects.Validate (Request.Object_Arg, C.Arg_Binding) then
                  Error_Reply := Wire.Schema_Mismatch_Reply ("argument object failed validation");
               else
                  Allowed := True;
               end if;
         end case;
      end;
   end Validate_Invoke;

   procedure Verify_Reply
     (S         : Instance;
      Role      : Role_Index;
      Ordinal   : Op_Ordinal;
      Candidate : Wire.Reply_Envelope;
      Verified  : out Wire.Reply_Envelope)
   is
      C : Op_Contract renames S.Roles (Role).Operations (Ordinal);
   begin
      if Candidate.Status /= Wire.Reply_Ok then
         Verified := Candidate;
         return;
      end if;
      if Candidate.Result_Kind /= C.Result_Kind then
         Verified := Wire.Schema_Mismatch_Reply ("server reply kind violated contract");
         return;
      end if;
      case C.Result_Kind is
         when Wire.None_Payload | Wire.Integer_Payload | Wire.Boolean_Payload =>
            Verified := Candidate;
         when Wire.Text_Payload =>
            if Candidate.Text_Length <= C.Result_Text_Limit then
               Verified := Candidate;
            else
               Verified := Wire.Schema_Mismatch_Reply ("server reply text exceeded limit");
            end if;
         when Wire.Object_Payload =>
            if CCL.Objects.Is_Bound (C.Result_Binding)
              and then Candidate.Result_Schema = CCL.Objects.Identity (C.Result_Binding)
              and then CCL.Objects.Validate (Candidate.Object_Result, C.Result_Binding)
            then
               Verified := Candidate;
            else
               Verified := Wire.Schema_Mismatch_Reply ("server reply object failed validation");
            end if;
      end case;
   end Verify_Reply;

   procedure Handle_Request
     (S             : Instance;
      State         : in out Service_State;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Request       : Wire.Request_Envelope;
      Reply         : out Wire.Reply_Envelope)
   is
      Role      : Role_Index;
      Ordinal   : Op_Ordinal;
      Allowed   : Boolean;
      Raw_Reply : Wire.Reply_Envelope;
   begin
      if Request.Op = Wire.OP_DESCRIBE then
         Handle_Describe (S, Caller_Domain, Caller_Badge, Reply);
         return;
      end if;

      Validate_Invoke (S, Caller_Domain, Caller_Badge, Request, Role, Ordinal, Reply, Allowed);
      if not Allowed then
         return;
      end if;

      Execute_Op (State, Role, Ordinal, Request, Raw_Reply);
      Verify_Reply (S, Role, Ordinal, Raw_Reply, Reply);
   end Handle_Request;

end CCL.IPC.Server;
