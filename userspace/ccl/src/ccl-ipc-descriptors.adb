pragma Ada_2022;
with CCL.Evaluation;
with CCL.Interface_Sources;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Objects.Views;
with CCL.VM;
with CuBit.Protocols.Stream_Connections;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;

package body CCL.IPC.Descriptors is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.IPC.Wire.Payload_Kind;
   use type CCL.Language.Interpretation_Status;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Types.Shape;
   use type CCL.Types.Type_Reference;
   use type CCL.Types.List_Result;
   use type CCL.Types.Import_Result;
   use type CuBit.Protocols.Stream_Connections.Connector_Direction;
   package Views renames CCL.Objects.Views;

   DESCRIPTOR_FUEL     : constant := 100_000;
   MAX_CANONICAL_BYTES : constant := 8_192;
   LOCAL_ENDPOINT_KEY  : constant CCL.Objects.Schema_Key :=
     [16#454E_4450_4F49_4E54#, 16#2D44_4553_432D_0001#, 0, 0];

   function Hash_Bytes_To_Key (Text : String) return CCL.Objects.Schema_Key is
      Message : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Text'Length) - 1);
      Digest  : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Key     : CCL.Objects.Schema_Key := [others => 0];
   begin
      for K in Text'Range loop
         Message (SPARKNaCl.N32 (K - Text'First)) := Character'Pos (Text (K));
      end loop;
      SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Message);
      for Word in Key'Range loop
         for B in 0 .. 7 loop
            Key (Word) := Shift_Left (Key (Word), 8) or
              Unsigned_64 (Digest (SPARKNaCl.Index_32 (Word * 8 + B)));
         end loop;
      end loop;
      return Key;
   end Hash_Bytes_To_Key;

   function Canonical_Descriptor_Digest
     (Descriptor_Text : String) return CCL.Catalog.Descriptor_Digest
   is
      Labeled : constant String := "CCL-IPC-DESCRIPTOR-V1:" & Descriptor_Text;
      Key     : constant CCL.Objects.Schema_Key := Hash_Bytes_To_Key (Labeled);
   begin
      return [0 => Key (0), 1 => Key (1), 2 => Key (2), 3 => Key (3)];
   end Canonical_Descriptor_Digest;

   function Canonical_Schema_Key
     (Types : CCL.Types.Registry;
      Root  : CCL.Types.Type_Reference) return CCL.Objects.Schema_Key
   is
      Buffer : String (1 .. MAX_CANONICAL_BYTES) := [others => ' '];
      Used   : Natural := 0;
      Ok     : Boolean := True;

      procedure Emit (Text : String) is
      begin
         if not Ok then
            return;
         end if;
         if Text'Length > MAX_CANONICAL_BYTES - Used then
            Ok := False;
            return;
         end if;
         if Text'Length > 0 then
            Buffer (Used + 1 .. Used + Text'Length) := Text;
            Used := Used + Text'Length;
         end if;
      end Emit;

      procedure Emit_Int (Value : Integer_64) is
         Img : constant String := Integer_64'Image (Value);
      begin
         if Img'Length > 0 and then Img (Img'First) = ' ' then
            Emit (Img (Img'First + 1 .. Img'Last));
         else
            Emit (Img);
         end if;
      end Emit_Int;

      procedure Walk (Ref : CCL.Types.Type_Reference; Depth : Natural) is
         Desc : CCL.Types.Description;
      begin
         if not Ok or else Depth > 24 or else not CCL.Types.Known (Types, Ref) then
            Ok := False;
            return;
         end if;
         Desc := CCL.Types.Describe (Types, Ref);
         case Desc.Form is
            when CCL.Types.Primitive =>
               Emit ("P:" & CCL.Types.Image (Desc.Identifier) & ";");
            when CCL.Types.Bounded =>
               Emit ("B:" & CCL.Types.Image (Desc.Identifier) & ":");
               Emit_Int (CCL.Types.Low_Of (Types, Ref));
               Emit (":");
               Emit_Int (CCL.Types.High_Of (Types, Ref));
               Emit (";");
            when CCL.Types.Sequence =>
               Emit ("L[");
               if Desc.Count >= 1 then
                  Walk (Desc.Parts (1).Payload, Depth + 1);
               else
                  Ok := False;
               end if;
               Emit ("]");
            when CCL.Types.Product =>
               Emit ("R:" & CCL.Types.Image (Desc.Identifier) & "{");
               for I in 1 .. Desc.Count loop
                  Emit (CCL.Types.Image (Desc.Parts (I).Identifier) & "=");
                  Walk (Desc.Parts (I).Payload, Depth + 1);
                  Emit (";");
               end loop;
               Emit ("}");
            when CCL.Types.Sum =>
               Emit ("S:" & CCL.Types.Image (Desc.Identifier) & "{");
               for I in 1 .. Desc.Count loop
                  Emit (CCL.Types.Image (Desc.Parts (I).Identifier) & "=");
                  Walk (Desc.Parts (I).Payload, Depth + 1);
                  Emit (";");
               end loop;
               Emit ("}");
            when CCL.Types.Resource =>
               Emit ("X:" & CCL.Types.Image (Desc.Identifier) & ";");
            when CCL.Types.Stream =>
               Emit ("ST[");
               if Desc.Count >= 1 then
                  Walk (Desc.Parts (1).Payload, Depth + 1);
               else
                  Ok := False;
               end if;
               Emit ("]");
            when CCL.Types.Async =>
               Emit ("AS[");
               if Desc.Count >= 1 then
                  Walk (Desc.Parts (1).Payload, Depth + 1);
               else
                  Ok := False;
               end if;
               Emit ("]");
            when CCL.Types.Callable =>
               Emit ("FN(");
               for I in 1 .. Desc.Count loop
                  Walk (Desc.Parts (I).Payload, Depth + 1);
                  Emit (",");
               end loop;
               Emit (")");
         end case;
      end Walk;
   begin
      Emit ("CCL-SCHEMA-V1:");
      Walk (Root, 0);
      if not Ok or else Used = 0 then
         return CCL.Objects.No_Schema;
      end if;
      return Hash_Bytes_To_Key (Buffer (1 .. Used));
   end Canonical_Schema_Key;

   procedure Resolve_Type_Spec
     (Types : in out CCL.Types.Registry;
      Spec  : String;
      Ref   : out CCL.Types.Type_Reference)
   is
      Elem_Ref : CCL.Types.Type_Reference;
      Status   : CCL.Types.List_Result;
   begin
      Ref := CCL.Types.Invalid_Type;
      if Spec'Length = 0 then
         return;
      end if;
      if Spec'Length > 6
        and then Spec (Spec'First .. Spec'First + 4) = "List<"
        and then Spec (Spec'Last) = '>'
      then
         declare
            Inner : constant String := Spec (Spec'First + 5 .. Spec'Last - 1);
         begin
            Resolve_Type_Spec (Types, Inner, Elem_Ref);
            if Elem_Ref = CCL.Types.Invalid_Type then
               return;
            end if;
            CCL.Types.Specialize_List (Types, Elem_Ref, Ref, Status);
            if Status not in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized then
               Ref := CCL.Types.Invalid_Type;
            end if;
         end;
      else
         Ref := CCL.Interface_Sources.Named_Type (Types, Spec);
      end if;
   end Resolve_Type_Spec;

   --  Split a descriptor into leading "(type ...)" declarations and the final
   --  "(Endpoint ...)" expression.
   procedure Split_Descriptor
     (Source         : String;
      Types_Last     : out Natural;
      Endpoint_First : out Natural;
      Valid          : out Boolean)
   is
      I     : Natural := Source'First;
      Depth : Natural;
      In_Str, Esc : Boolean;
      Form_Start : Natural;
      function Is_Space (C : Character) return Boolean is
        (C in ' ' | ASCII.HT | ASCII.LF | ASCII.CR);
      procedure Skip is
      begin
         while I <= Source'Last loop
            if Is_Space (Source (I)) then
               I := I + 1;
            elsif Source (I) = '#' then
               while I <= Source'Last and then Source (I) not in ASCII.LF | ASCII.CR loop
                  I := I + 1;
               end loop;
            else
               exit;
            end if;
         end loop;
      end Skip;
   begin
      Types_Last := (if Source'Length > 0 then Source'First - 1 else 0);
      Endpoint_First := 0;
      Valid := False;
      if Source'Length = 0 then
         return;
      end if;

      loop
         Skip;
         if I > Source'Last then
            return;
         end if;
         if Source (I) /= '(' then
            return;
         end if;
         Form_Start := I;
         declare
            Has_Type : constant Boolean :=
              Form_Start + 5 <= Source'Last
              and then Source (Form_Start .. Form_Start + 4) = "(type"
              and then Is_Space (Source (Form_Start + 5));
         begin
            if not Has_Type then
               Endpoint_First := Form_Start;
               Valid := True;
               return;
            end if;
         end;

         --  Advance past one balanced "(type ...)" form.
         Depth := 0;
         In_Str := False;
         Esc := False;
         while I <= Source'Last loop
            declare
               C : constant Character := Source (I);
            begin
               if In_Str then
                  if Esc then
                     Esc := False;
                  elsif C = '\' then
                     Esc := True;
                  elsif C = '"' then
                     In_Str := False;
                  end if;
               elsif C = '"' then
                  In_Str := True;
               elsif C = '#' then
                  while I <= Source'Last and then Source (I) not in ASCII.LF | ASCII.CR loop
                     I := I + 1;
                  end loop;
               elsif C = '(' then
                  Depth := Depth + 1;
               elsif C = ')' then
                  if Depth = 0 then
                     return;
                  end if;
                  Depth := Depth - 1;
                  if Depth = 0 then
                     Types_Last := I;
                     I := I + 1;
                     exit;
                  end if;
               end if;
            end;
            I := I + 1;
         end loop;
         if Depth /= 0 then
            return;
         end if;
      end loop;
   end Split_Descriptor;

   function Pass_Through_Outlet
     (Endpoint : Parsed_Endpoint;
      Port_Idx : Port_Index) return Natural
   is
      Inlet_Count  : Natural := 0;
      Outlet_Count : Natural := 0;
      Sole_Outlet  : Natural := 0;
      Is_Primary   : Boolean := False;
   begin
      if Natural (Port_Idx) > Endpoint.Port_Total
        or else not Endpoint.Ports (Port_Idx).Defined
        or else Endpoint.Ports (Port_Idx).Direction /= CuBit.Protocols.Stream_Connections.Inlet
      then
         return 0;
      end if;

      for P in 1 .. Endpoint.Port_Total loop
         if Endpoint.Ports (P).Defined then
            if Endpoint.Ports (P).Direction = CuBit.Protocols.Stream_Connections.Inlet then
               Inlet_Count := Inlet_Count + 1;
               if P = Natural (Port_Idx) and then Inlet_Count = 1 then
                  Is_Primary := True;
               end if;
            else
               Outlet_Count := Outlet_Count + 1;
               Sole_Outlet := P;
            end if;
         end if;
      end loop;

      if Is_Primary
        and then Outlet_Count = 1
        and then Endpoint.Ports (Port_Index (Sole_Outlet)).Element_Schema =
                 Endpoint.Ports (Port_Idx).Element_Schema
      then
         return Sole_Outlet;
      end if;
      return 0;
   end Pass_Through_Outlet;

   procedure Parse_And_Publish
     (Descriptor_Text : String;
      Catalog         : in out CCL.Catalog.Interface_Catalog;
      Endpoint        : out Parsed_Endpoint;
      Status          : out Parse_Status;
      Override_Name   : String := "")
   is
      Types_Last     : Natural := 0;
      Endpoint_First : Natural := 0;
      Split_Ok       : Boolean := False;
      Service_Types  : CCL.Types.Registry;
      Candidate_Cat  : CCL.Catalog.Interface_Catalog := Catalog;
      Schema_Types   : CCL.Types.Registry;
      Types_Ok       : Boolean := False;
      Eval_Res       : CCL.Language.Object_Interpretation_Result;
      Snap           : Views.Snapshot;
      Snap_Ok        : Boolean := False;
      Root_Cur       : Views.Cursor;
      Interface_Desc : CCL.Catalog.Interface_Descriptor;
      Cat_Err        : CCL.Catalog.Catalog_Error;

      function Decode_Tier (Choice : CCL.Types.Component_Count) return Role_Tier is
        (case Choice is
            when 2      => Admin_Control,
            when 3      => TCB_Hardware,
            when others => Standard);

      function Decode_Authority (Choice : CCL.Types.Component_Count) return CCL.VM.Authority_Class is
        (case Choice is
            when 2      => CCL.VM.Control_Authority,
            when 3      => CCL.VM.Secret_Use_Authority,
            when 4      => CCL.VM.Network_Authority,
            when others => CCL.VM.Observe_Authority);

      function Decode_Ring (Choice : CCL.Types.Component_Count) return Ring_Mode is
        (case Choice is
            when 1      => Lossless,
            when 3      => Realtime,
            when others => Broadcast);

      function Decode_Signal (Choice : CCL.Types.Component_Count) return Signal_Kind is
        (case Choice is
            when 2      => Level,
            when 3      => Edge,
            when others => Stream);

      function Decode_Producers (Choice : CCL.Types.Component_Count) return Producers_Mode is
        (if Choice = 2 then Multiple_Producers else Single_Producer);

      function Decode_Consumers (Choice : CCL.Types.Component_Count) return Consumers_Mode is
        (if Choice = 1 then Single_Consumer else Multiple_Consumers);

      procedure Decode_Value_Spec
        (Cur        : Views.Cursor;
         Allow_Unit : Boolean;
         Kind       : out Wire.Payload_Kind;
         Text_Limit : out CCL.Host_Values.Text_Length;
         Binding    : out CCL.Objects.Binding;
         Ok         : out Boolean)
      is
         Alt : constant CCL.Types.Component_Count := Views.Alternative (Snap, Cur);
      begin
         Kind := Wire.None_Payload;
         Text_Limit := 0;
         Ok := False;
         case Alt is
            when 1 =>  --  Unit
               if Allow_Unit then
                  Kind := Wire.None_Payload;
                  Ok := True;
               end if;
            when 2 =>  --  Int
               Kind := Wire.Integer_Payload;
               Ok := True;
            when 3 =>  --  Bool
               Kind := Wire.Boolean_Payload;
               Ok := True;
            when 4 =>  --  Text Integer
               declare
                  Lim : constant Integer_64 :=
                    Integer_64 (Views.Scalar (Snap, Views.Payload (Snap, Cur)).First);
               begin
                  if Lim in 1 .. Integer_64 (CCL.Host_Values.Maximum_Text_Length) then
                     Kind := Wire.Text_Payload;
                     Text_Limit := CCL.Host_Values.Text_Length (Lim);
                     Ok := True;
                  end if;
               end;
            when 5 =>  --  Object String
               declare
                  Type_Spec : constant String := Views.Text (Snap, Views.Payload (Snap, Cur));
                  Ref       : CCL.Types.Type_Reference;
                  Key       : CCL.Objects.Schema_Key;
                  Bind_Ok   : Boolean;
                  Pub_Ref   : CCL.Types.Type_Reference;
                  Imp_Res   : CCL.Types.Import_Result;
                  Pub_Res   : CCL.Objects.Catalog.Publication_Result;
               begin
                  Resolve_Type_Spec (Service_Types, Type_Spec, Ref);
                  if Ref = CCL.Types.Invalid_Type
                    or else not CCL.Objects.Persistable (Service_Types, Ref)
                  then
                     return;
                  end if;
                  Key := Canonical_Schema_Key (Service_Types, Ref);
                  if Key = CCL.Objects.No_Schema then
                     return;
                  end if;
                  CCL.Objects.Bind (Service_Types, Ref, Key, Binding, Bind_Ok);
                  if not Bind_Ok then
                     return;
                  end if;
                  CCL.Catalog.Publish_Type (Candidate_Cat, Service_Types, Ref, Pub_Ref, Imp_Res);
                  if Imp_Res /= CCL.Types.Imported then
                     return;
                  end if;
                  CCL.Catalog.Publish_Schema (Candidate_Cat, Binding, Pub_Res);
                  if Pub_Res not in CCL.Objects.Catalog.Published
                                  | CCL.Objects.Catalog.Already_Published
                  then
                     return;
                  end if;
                  Kind := Wire.Object_Payload;
                  Ok := True;
               end;
            when others =>
               null;
         end case;
      end Decode_Value_Spec;

      procedure Decode_Ports
        (List_Cur  : Views.Cursor;
         Direction : Port_Direction;
         Ok        : out Boolean)
      is
         Item_Cur : Views.Cursor := Views.First_Element (Snap, List_Cur);
      begin
         Ok := True;
         while Views.Is_Valid (Snap, Item_Cur) loop
            if Endpoint.Port_Total = MAX_PORTS_PER_ENDPOINT then
               Status := Descriptor_Too_Many_Ports;
               Ok := False;
               return;
            end if;
            declare
               P_Name  : constant String := Views.Text (Snap, Views.Field (Snap, Item_Cur, 1));
               E_Name  : constant String := Views.Text (Snap, Views.Field (Snap, Item_Cur, 2));
               R_Mode  : constant Ring_Mode :=
                 Decode_Ring (Views.Alternative (Snap, Views.Field (Snap, Item_Cur, 3)));
               P_Pages : constant Integer_64 :=
                 Integer_64 (Views.Scalar (Snap, Views.Field (Snap, Item_Cur, 4)).First);
               Mult_Alt : constant CCL.Types.Component_Count :=
                 Views.Alternative (Snap, Views.Field (Snap, Item_Cur, 5));
               S_Kind  : constant Signal_Kind :=
                 Decode_Signal (Views.Alternative (Snap, Views.Field (Snap, Item_Cur, 6)));
               P_Prod  : constant Producers_Mode :=
                 (if Direction = CuBit.Protocols.Stream_Connections.Inlet
                  then Decode_Producers (Mult_Alt) else Single_Producer);
               P_Cons  : constant Consumers_Mode :=
                 (if Direction = CuBit.Protocols.Stream_Connections.Outlet
                  then Decode_Consumers (Mult_Alt) else Multiple_Consumers);
               E_Ref   : CCL.Types.Type_Reference;
               E_Key   : CCL.Objects.Schema_Key;
               Cells   : Natural;
               Wire_Sz : Unsigned_32;
               Pub_Ref : CCL.Types.Type_Reference;
               Imp_Res : CCL.Types.Import_Result;
               P_Bind  : CCL.Objects.Binding;
               Bind_Ok : Boolean;
               Pub_Res : CCL.Objects.Catalog.Publication_Result;
            begin
               if P_Name'Length not in 1 .. CCL.Types.Maximum_Name_Length
                 or else E_Name'Length not in 1 .. CCL.Types.Maximum_Name_Length
                 or else P_Pages not in 1 .. 128
               then
                  Status := Descriptor_Malformed;
                  Ok := False;
                  return;
               end if;
               Resolve_Type_Spec (Service_Types, E_Name, E_Ref);
               if E_Ref = CCL.Types.Invalid_Type
                 or else not CCL.Objects.Persistable (Service_Types, E_Ref)
               then
                  Status := Descriptor_Type_Error;
                  Ok := False;
                  return;
               end if;
               E_Key := Canonical_Schema_Key (Service_Types, E_Ref);
               if E_Key = CCL.Objects.No_Schema then
                  Status := Descriptor_Type_Error;
                  Ok := False;
                  return;
               end if;
               CCL.Objects.Bind (Service_Types, E_Ref, E_Key, P_Bind, Bind_Ok);
               if not Bind_Ok then
                  Status := Descriptor_Type_Error;
                  Ok := False;
                  return;
               end if;
               CCL.Catalog.Publish_Type (Candidate_Cat, Service_Types, E_Ref, Pub_Ref, Imp_Res);
               if Imp_Res /= CCL.Types.Imported then
                  Status := Descriptor_Catalog_Error;
                  Ok := False;
                  return;
               end if;
               CCL.Catalog.Publish_Schema (Candidate_Cat, P_Bind, Pub_Res);
               if Pub_Res not in CCL.Objects.Catalog.Published
                               | CCL.Objects.Catalog.Already_Published
               then
                  Status := Descriptor_Catalog_Error;
                  Ok := False;
                  return;
               end if;
               Cells := Natural'Max (1, Natural (CCL.Types.Cells (Service_Types, E_Ref)));
               Wire_Sz := Unsigned_32 (Cells) * 16;
               if Wire_Sz > Unsigned_32 (P_Pages) * 4_096 then
                  Status := Descriptor_Malformed;
                  Ok := False;
                  return;
               end if;
               Endpoint.Port_Total := Endpoint.Port_Total + 1;
               Endpoint.Ports (Endpoint.Port_Total) :=
                 (Defined           => True,
                  Name              => CCL.Types.Named (P_Name),
                  Direction         => Direction,
                  Element_Type_Name => CCL.Types.Named (E_Name),
                  Element_Schema    => E_Key,
                  Element_Wire_Size => Wire_Sz,
                  Signal            => S_Kind,
                  Mode              => R_Mode,
                  Pages             => Ring_Page_Count (P_Pages),
                  Producers         => P_Prod,
                  Consumers         => P_Cons);
            end;
            Item_Cur := Views.Next_Element (Snap, List_Cur, Item_Cur);
         end loop;
      end Decode_Ports;
   begin
      Endpoint := (others => <>);
      Status := Descriptor_Malformed;

      if Descriptor_Text'Length = 0 or else Descriptor_Text'Length > MAX_DESCRIPTOR_BYTES then
         return;
      end if;

      Split_Descriptor (Descriptor_Text, Types_Last, Endpoint_First, Split_Ok);
      if not Split_Ok then
         return;
      end if;

      --  1. Declare the service's own types (if any) into Service_Types.
      if Types_Last >= Descriptor_Text'First then
         CCL.Interface_Sources.Declare_Types
           (Descriptor_Text (Descriptor_Text'First .. Types_Last),
            Service_Types, Types_Ok);
         if not Types_Ok then
            Status := Descriptor_Type_Error;
            return;
         end if;
      end if;

      --  2. Evaluate the (Endpoint ...) expression purely against ENDPOINT_SCHEMA_SOURCE.
      CCL.Interface_Sources.Declare_Types (ENDPOINT_SCHEMA_SOURCE, Schema_Types, Types_Ok);
      if not Types_Ok then
         return;
      end if;

      declare
         Full_Source  : constant String :=
           ENDPOINT_SCHEMA_SOURCE & " " &
           Descriptor_Text (Endpoint_First .. Descriptor_Text'Last);
         Endpoint_Ref : constant CCL.Types.Type_Reference :=
           CCL.Interface_Sources.Named_Type (Schema_Types, "Endpoint");
         Endpoint_Bind : CCL.Objects.Binding;
         Bind_Ok       : Boolean;
      begin
         CCL.Objects.Bind (Schema_Types, Endpoint_Ref, LOCAL_ENDPOINT_KEY, Endpoint_Bind, Bind_Ok);
         if not Bind_Ok then
            return;
         end if;
         CCL.Evaluation.Evaluate_Object
           (Source   => Full_Source,
            Fuel     => DESCRIPTOR_FUEL,
            Expected => Endpoint_Bind,
            Result   => Eval_Res);
         if Eval_Res.Status /= CCL.Language.Succeeded or else not Eval_Res.Has_Value then
            return;
         end if;
         Views.Capture (Snap, Endpoint_Bind, Eval_Res.Value, Snap_Ok);
         if not Snap_Ok then
            return;
         end if;
      end;

      Root_Cur := Views.Root (Snap);
      declare
         Name_Text : constant String := Views.Text (Snap, Views.Field (Snap, Root_Cur, 1));
         Maj_Val   : constant Integer_64 :=
           Integer_64 (Views.Scalar (Snap, Views.Field (Snap, Root_Cur, 2)).First);
         Min_Val   : constant Integer_64 :=
           Integer_64 (Views.Scalar (Snap, Views.Field (Snap, Root_Cur, 3)).First);
         Tier_Val  : constant Role_Tier :=
           Decode_Tier (Views.Alternative (Snap, Views.Field (Snap, Root_Cur, 4)));
         Ops_Cur   : constant Views.Cursor := Views.Field (Snap, Root_Cur, 5);
         In_Cur    : constant Views.Cursor := Views.Field (Snap, Root_Cur, 6);
         Out_Cur   : constant Views.Cursor := Views.Field (Snap, Root_Cur, 7);
         Digest    : constant CCL.Catalog.Descriptor_Digest :=
           Canonical_Descriptor_Digest (Descriptor_Text);
         Op_Cur    : Views.Cursor := Views.First_Element (Snap, Ops_Cur);
         Ports_Ok  : Boolean;
         Effective_Name : constant String :=
           (if Override_Name'Length > 0 then Override_Name else Name_Text);
         Catalog_Digest : constant CCL.Catalog.Descriptor_Digest :=
           (if Override_Name'Length > 0
            then Canonical_Descriptor_Digest
                   ("ALIAS:" & Effective_Name & ":" & Descriptor_Text)
            else Digest);
      begin
         if Name_Text'Length not in 1 .. CCL.Catalog.MAX_NAME_LENGTH
           or else Effective_Name'Length not in 1 .. CCL.Catalog.MAX_NAME_LENGTH
           or else Maj_Val not in 1 .. 65_535
           or else Min_Val not in 0 .. 65_535
         then
            return;
         end if;

         Endpoint.Name := Make_Endpoint_Name (Effective_Name);
         Endpoint.Major := Unsigned_16 (Maj_Val);
         Endpoint.Minor := Unsigned_16 (Min_Val);
         Endpoint.Tier := Tier_Val;
         Endpoint.Digest := Digest;

         CCL.Catalog.Define_Interface
           (Name   => Effective_Name,
            Major  => Endpoint.Major,
            Minor  => Endpoint.Minor,
            Digest => Catalog_Digest,
            Item   => Interface_Desc,
            Error  => Cat_Err);
         if Cat_Err /= CCL.Catalog.Catalog_Valid then
            Status := Descriptor_Catalog_Error;
            return;
         end if;

         --  3. Decode Operations (ordinals 1 .. N in declaration order).
         while Views.Is_Valid (Snap, Op_Cur) loop
            if Endpoint.Op_Total = MAX_OPS_PER_ENDPOINT then
               Status := Descriptor_Too_Many_Ops;
               return;
            end if;
            declare
               O_Name   : constant String := Views.Text (Snap, Views.Field (Snap, Op_Cur, 1));
               Arg_Cur  : constant Views.Cursor := Views.Field (Snap, Op_Cur, 2);
               Res_Cur  : constant Views.Cursor := Views.Field (Snap, Op_Cur, 3);
               Auth     : constant CCL.VM.Authority_Class :=
                 Decode_Authority (Views.Alternative (Snap, Views.Field (Snap, Op_Cur, 4)));
               A_Kind   : Wire.Payload_Kind;
               A_Lim    : CCL.Host_Values.Text_Length;
               A_Bind   : CCL.Objects.Binding;
               A_Ok     : Boolean;
               R_Kind   : Wire.Payload_Kind;
               R_Lim    : CCL.Host_Values.Text_Length;
               R_Bind   : CCL.Objects.Binding;
               R_Ok     : Boolean;
               Params   : CCL.Catalog.Parameter_Count;
               Imp      : CCL.Host_Values.Import_Declaration := (others => <>);
               Op_Desc  : CCL.Catalog.Operation_Descriptor;
               Ord      : Op_Ordinal;
            begin
               if O_Name'Length not in 1 .. CCL.Types.Maximum_Name_Length then
                  Status := Descriptor_Malformed;
                  return;
               end if;
               Decode_Value_Spec (Arg_Cur, Allow_Unit => True,
                                  Kind => A_Kind, Text_Limit => A_Lim,
                                  Binding => A_Bind, Ok => A_Ok);
               if not A_Ok then
                  Status := Descriptor_Type_Error;
                  return;
               end if;
               Decode_Value_Spec (Res_Cur, Allow_Unit => False,
                                  Kind => R_Kind, Text_Limit => R_Lim,
                                  Binding => R_Bind, Ok => R_Ok);
               if not R_Ok then
                  Status := Descriptor_Type_Error;
                  return;
               end if;

               Params := (if A_Kind = Wire.None_Payload then 0 else 1);
               Imp.Argument := Wire.Host_Kind_Of (A_Kind);
               Imp.Result := Wire.Host_Kind_Of (R_Kind);
               Imp.Authority := Auth;
               Imp.Argument_Text_Limit := CCL.Host_Values.Text_Limit (A_Lim);
               Imp.Result_Text_Limit := CCL.Host_Values.Text_Limit (R_Lim);
               if A_Kind = Wire.Object_Payload then
                  Imp.Argument_Schema := CCL.Objects.Identity (A_Bind);
               end if;
               if R_Kind = Wire.Object_Payload then
                  Imp.Result_Schema := CCL.Objects.Identity (R_Bind);
               end if;

               CCL.Catalog.Define_Host_Operation
                 (Name       => O_Name,
                  Parameters => Params,
                  Import     => Imp,
                  Item       => Op_Desc,
                  Error      => Cat_Err);
               if Cat_Err /= CCL.Catalog.Catalog_Valid then
                  Status := Descriptor_Catalog_Error;
                  return;
               end if;
               CCL.Catalog.Add_Operation (Interface_Desc, Op_Desc, Cat_Err);
               if Cat_Err /= CCL.Catalog.Catalog_Valid then
                  Status := Descriptor_Catalog_Error;
                  return;
               end if;

               Endpoint.Op_Total := Endpoint.Op_Total + 1;
               Ord := Op_Ordinal (Endpoint.Op_Total);
               Endpoint.Operations (Ord) :=
                 (Defined           => True,
                  Name              => CCL.Types.Named (O_Name),
                  Ordinal           => Ord,
                  Parameters        => Params,
                  Arg_Kind          => A_Kind,
                  Arg_Text_Limit    => A_Lim,
                  Arg_Binding       => A_Bind,
                  Result_Kind       => R_Kind,
                  Result_Text_Limit => R_Lim,
                  Result_Binding    => R_Bind,
                  Import            => Imp);
            end;
            Op_Cur := Views.Next_Element (Snap, Ops_Cur, Op_Cur);
         end loop;

         --  4. Decode Inlets and Outlets (Stream<T> ring ports).
         Decode_Ports (In_Cur, CuBit.Protocols.Stream_Connections.Inlet, Ports_Ok);
         if not Ports_Ok then
            return;
         end if;
         Decode_Ports (Out_Cur, CuBit.Protocols.Stream_Connections.Outlet, Ports_Ok);
         if not Ports_Ok then
            return;
         end if;

         --  4b. Publish every declared Outlet and Inlet as a typed Stream<T>
         --  catalog operation so pure CCL expressions like
         --    (osc.out) |> filter.in |> fx.in |> mixer.in
         --  and multi-input routing like (lfo.out) |> filter.cv type-check
         --  statically with zero custom syntax.
         for P in 1 .. Endpoint.Port_Total loop
            declare
               Port_Ord  : constant Port_Index := Port_Index (P);
               Port_Spec : Port_Contract renames Endpoint.Ports (Port_Ord);
               E_Name    : constant String := CCL.Types.Image (Port_Spec.Element_Type_Name);
               Elem_Kind : CCL.Host_Values.Value_Kind := CCL.Host_Values.Object_Value;
               Elem_Key  : CCL.Objects.Schema_Key := Port_Spec.Element_Schema;
               Elem_Lim  : CCL.Host_Values.Text_Limit := 0;
               Imp       : CCL.Host_Values.Import_Declaration := (others => <>);
               Params    : CCL.Catalog.Parameter_Count := 0;
               Op_Desc   : CCL.Catalog.Operation_Descriptor;
               Pass_Out  : Natural;
            begin
               if E_Name = "Integer" then
                  Elem_Kind := CCL.Host_Values.Integer_Value;
                  Elem_Key := CCL.Objects.No_Schema;
               elsif E_Name = "Boolean" then
                  Elem_Kind := CCL.Host_Values.Boolean_Value;
                  Elem_Key := CCL.Objects.No_Schema;
               elsif E_Name = "String" then
                  Elem_Kind := CCL.Host_Values.Text_Value;
                  Elem_Key := CCL.Objects.No_Schema;
                  Elem_Lim := CCL.Host_Values.Maximum_Text_Length;
               end if;

               if Port_Spec.Direction = CuBit.Protocols.Stream_Connections.Outlet then
                  Params := 0;
                  Imp.Argument := CCL.Host_Values.Integer_Value;
                  Imp.Result := Elem_Kind;
                  Imp.Result_Schema := Elem_Key;
                  Imp.Result_Text_Limit := Elem_Lim;
                  Imp.Result_Stream := True;
                  Imp.Authority := CCL.VM.Observe_Authority;
               else
                  Params := 1;
                  Imp.Argument := Elem_Kind;
                  Imp.Argument_Schema := Elem_Key;
                  Imp.Argument_Text_Limit := Elem_Lim;
                  Imp.Argument_Stream := True;
                  Imp.Authority := CCL.VM.Control_Authority;
                  Pass_Out := Pass_Through_Outlet (Endpoint, Port_Ord);
                  if Pass_Out > 0 then
                     Imp.Result := Elem_Kind;
                     Imp.Result_Schema := Elem_Key;
                     Imp.Result_Text_Limit := Elem_Lim;
                     Imp.Result_Stream := True;
                  else
                     Imp.Result := CCL.Host_Values.Text_Value;
                     Imp.Result_Text_Limit := 256;
                  end if;
               end if;

               CCL.Catalog.Define_Host_Operation
                 (Name       => CCL.Types.Image (Port_Spec.Name),
                  Parameters => Params,
                  Import     => Imp,
                  Item       => Op_Desc,
                  Error      => Cat_Err);
               if Cat_Err /= CCL.Catalog.Catalog_Valid then
                  Status := Descriptor_Catalog_Error;
                  return;
               end if;
               CCL.Catalog.Add_Operation (Interface_Desc, Op_Desc, Cat_Err);
               if Cat_Err /= CCL.Catalog.Catalog_Valid then
                  Status := Descriptor_Catalog_Error;
                  return;
               end if;
            end;
         end loop;

         --  5. Publish interface (operations + typed Stream<T> ports).
         if Endpoint.Op_Total > 0 or else Endpoint.Port_Total > 0 then
            CCL.Catalog.Publish (Candidate_Cat, Interface_Desc, Cat_Err);
            if Cat_Err /= CCL.Catalog.Catalog_Valid then
               Status := Descriptor_Catalog_Error;
               return;
            end if;
         else
            Status := Descriptor_Malformed;
            return;
         end if;

         Catalog := Candidate_Cat;
         Endpoint.Valid := True;
         Status := Descriptor_Valid;
      end;
   end Parse_And_Publish;
end CCL.IPC.Descriptors;
