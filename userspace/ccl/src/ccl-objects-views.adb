with CCL.Types.Correspondence;

package body CCL.Objects.Views with SPARK_Mode is
   use CCL.Types;

   procedure Clear (Object : in out Sized_Snapshot) is
   begin
      Object.Ready := False; Object.Used := 0;
      Object.Contract := (others => <>);
      --  Field by field, in place: a snapshot may be large.
      Object.Value.Schema := No_Schema;
      Object.Value.Version := Format_Version;
      Object.Value.Used_Cells := 0;
      Object.Value.Used_Bytes := 0;
      Object.Value.Reserved := 0;
      for I in Object.Value.Cells'Range loop
         Object.Value.Cells (I) := Unit_Cell;
      end loop;
      for I in Object.Value.Text'Range loop
         Object.Value.Text (I) := Character'Val (0);
      end loop;
      for I in Object.Entries'Range loop
         Object.Entries (I) := (others => <>);
      end loop;
      -- Epoch is never reset: recapturing into the same owner cannot revive
      -- a position saved before Clear or a failed Capture.
   end Clear;

   --  UI-066.6: Single-pass, O(1)-stack iterative validator and indexer.
   --  Stores traversal parent links and sibling cursors directly inside the
   --  caller-owned Object.Entries array, eliminating the 131 KB Work_Stacks
   --  local variable so Capture runs safely on small worker-thread stacks.
   procedure Validate_And_Index
     (Object : in out Sized_Snapshot; Contract : Binding; Accepted : out Boolean)
   is
      Seen       : Position_Count := 0;
      Text_End   : Natural range 0 .. VALUE_TEXT_CEILING := 0;
      Cur_Parent : Position_Count := 0;
      Cur_Kind   : Type_Reference := Contract.Root;
      Cur_Node   : Position_Count := 0;
      Entering   : Boolean := True;
      D          : Types.Description;
   begin
      Accepted := False;
      if not Is_Bound (Contract)
        or else Object.Value.Schema /= Identity (Contract)
        or else Object.Value.Version /= Format_Version
        or else Object.Value.Reserved /= 0
        or else Object.Value.Used_Cells not in 1 .. Unsigned_32 (VALUE_CELL_CEILING)
        or else Object.Value.Used_Bytes > Unsigned_32 (VALUE_TEXT_CEILING)
      then
         return;
      end if;
      Object.Contract := Contract;
      Object.Used := Natural (Object.Value.Used_Cells);
      if Object.Used > Object.Cell_Room
        or else Natural (Object.Value.Used_Bytes) > Object.Text_Room
      then
         return;
      end if;

      for Step in 1 .. 2 * Object.Used + 1 loop
         if Entering then
            if Seen >= Object.Used then
               return;
            end if;
            Seen := Seen + 1;
            Object.Entries (Seen).Kind := Cur_Kind;
            Object.Entries (Seen).Parent := Cur_Parent;
            Object.Entries (Seen).Choice := 0;
            Object.Entries (Seen).Next_Part := 0;
            Object.Entries (Seen).Rem_Items := 0;

            declare
               C : constant Cell := Object.Value.Cells (Seen);
            begin
               if Cur_Kind = String_Type then
                  if C.First /= Unsigned_64 (Text_End)
                    or else C.Second > Unsigned_64 (VALUE_TEXT_CEILING)
                    or else C.Second > Unsigned_64 (Object.Text_Room)
                  then
                     return;
                  end if;
                  declare
                     Length : constant Natural range 0 .. VALUE_TEXT_CEILING := Natural (C.Second);
                  begin
                     if Length > Object.Text_Room - Text_End then
                        return;
                     end if;
                     Object.Entries (Seen).Text_First := Text_End + 1;
                     Text_End := Text_End + Length;
                     Object.Entries (Seen).Text_Last := Text_End;
                  end;
                  Object.Entries (Seen).Last := Seen;
                  Cur_Node := Seen;
                  Entering := False;
               else
                  if C.Second /= 0 then
                     return;
                  end if;
                  case Cur_Kind is
                     when Integer_Type =>
                        Object.Entries (Seen).Last := Seen;
                        Cur_Node := Seen;
                        Entering := False;
                     when Boolean_Type =>
                        if C.First > 1 then return; end if;
                        Object.Entries (Seen).Last := Seen;
                        Cur_Node := Seen;
                        Entering := False;
                     when Character_Type =>
                        if C.First > 255 then return; end if;
                        Object.Entries (Seen).Last := Seen;
                        Cur_Node := Seen;
                        Entering := False;
                     when Unit_Type =>
                        if C.First /= 0 then return; end if;
                        Object.Entries (Seen).Last := Seen;
                        Cur_Node := Seen;
                        Entering := False;
                     when Declared_Type =>
                        D := Types.Describe (Contract.Types, Cur_Kind);
                        case D.Form is
                           when Bounded =>
                              if Integer_Of (C) not in Types.Low_Of (Contract.Types, Cur_Kind) ..
                                                       Types.High_Of (Contract.Types, Cur_Kind)
                              then
                                 return;
                              end if;
                              Object.Entries (Seen).Last := Seen;
                              Cur_Node := Seen;
                              Entering := False;
                           when Primitive | Resource | Callable | Stream | Async =>
                              return;
                           when Sequence =>
                              if D.Count /= 1 or else C.First > Unsigned_64 (Object.Used - Seen) then
                                 return;
                              end if;
                              if C.First = 0 then
                                 Object.Entries (Seen).Last := Seen;
                                 Cur_Node := Seen;
                                 Entering := False;
                              else
                                 Object.Entries (Seen).Rem_Items := C.First - 1;
                                 Cur_Parent := Seen;
                                 Cur_Kind := D.Parts (1).Payload;
                                 Entering := True;
                              end if;
                           when Product =>
                              if C.First /= Unsigned_64 (D.Count) then
                                 return;
                              end if;
                              if D.Count = 0 then
                                 Object.Entries (Seen).Last := Seen;
                                 Cur_Node := Seen;
                                 Entering := False;
                              else
                                 Object.Entries (Seen).Next_Part :=
                                   (if D.Count > 1 then 2 else 0);
                                 Cur_Parent := Seen;
                                 Cur_Kind := D.Parts (1).Payload;
                                 Entering := True;
                              end if;
                           when Sum =>
                              if C.First not in 1 .. Unsigned_64 (D.Count) then
                                 return;
                              end if;
                              declare
                                 P : constant Component_Index := Component_Index (C.First);
                              begin
                                 Object.Entries (Seen).Choice := P;
                                 Cur_Parent := Seen;
                                 Cur_Kind := D.Parts (P).Payload;
                                 Entering := True;
                              end;
                        end case;
                     when others =>
                        return;
                  end case;
               end if;
            end;
         else
            --  Ascend from completed subtree rooted at Cur_Node.
            declare
               P : constant Position_Count := Object.Entries (Cur_Node).Parent;
            begin
               if P = 0 then
                  Accepted := Seen = Object.Used
                    and then Unsigned_32 (Text_End) = Object.Value.Used_Bytes;
                  Object.Ready := Accepted;
                  return;
               end if;
               D := Types.Describe (Contract.Types, Object.Entries (P).Kind);
               case D.Form is
                  when Sequence =>
                     if Object.Entries (P).Rem_Items > 0 then
                        Object.Entries (P).Rem_Items := Object.Entries (P).Rem_Items - 1;
                        Cur_Parent := P;
                        Cur_Kind := D.Parts (1).Payload;
                        Entering := True;
                     else
                        Object.Entries (P).Last := Seen;
                        Cur_Node := P;
                        Entering := False;
                     end if;
                  when Product =>
                     if Object.Entries (P).Next_Part in 1 .. D.Count then
                        declare
                           Idx : constant Component_Index := Object.Entries (P).Next_Part;
                        begin
                           Object.Entries (P).Next_Part :=
                             (if Idx < D.Count then Idx + 1 else 0);
                           Cur_Parent := P;
                           Cur_Kind := D.Parts (Idx).Payload;
                           Entering := True;
                        end;
                     else
                        Object.Entries (P).Last := Seen;
                        Cur_Node := P;
                        Entering := False;
                     end if;
                  when Sum =>
                     Object.Entries (P).Last := Seen;
                     Cur_Node := P;
                     Entering := False;
                  when others =>
                     return;
               end case;
            end;
         end if;
      end loop;
   end Validate_And_Index;

   procedure Capture
     (Object : in out Sized_Snapshot; Contract : Binding; Value : Sized_Image; Accepted : out Boolean)
   is
   begin
      Clear (Object); Accepted := False;
      if Object.Epoch = Unsigned_64'Last then return; end if;
      Object.Epoch := Object.Epoch + 1;
      if Value.Used_Cells not in 1 .. Unsigned_32 (VALUE_CELL_CEILING) or else
        Value.Used_Bytes > Unsigned_32 (VALUE_TEXT_CEILING)
      then return; end if;
      declare
         Cells : constant Positive := Positive (Value.Used_Cells);
         Bytes : constant Natural := Natural (Value.Used_Bytes);
      begin
         if Cells > Object.Cell_Room or else Cells > Value.Cell_Room or else
           Bytes > Object.Text_Room or else Bytes > Value.Text_Room
         then return; end if;
         --  Verify canonical zeroing of unused storage in Value.
         for I in Cells + 1 .. Value.Cell_Room loop
            if Value.Cells (I) /= Unit_Cell then return; end if;
         end loop;
         for I in Bytes + 1 .. Value.Text_Room loop
            if Value.Text (I) /= Character'Val (0) then return; end if;
         end loop;
         Object.Value.Schema := Value.Schema;
         Object.Value.Version := Value.Version;
         Object.Value.Used_Cells := Value.Used_Cells;
         Object.Value.Used_Bytes := Value.Used_Bytes;
         Object.Value.Reserved := Value.Reserved;
         Object.Value.Cells (1 .. Cells) := Value.Cells (1 .. Cells);
         Object.Value.Text (1 .. Bytes) := Value.Text (1 .. Bytes);
      end;
      Validate_And_Index (Object, Contract, Accepted);
   end Capture;

   procedure Capture
     (Object : in out Sized_Snapshot; Contract : Binding; Value : Image; Accepted : out Boolean) is
   begin
      Clear (Object); Accepted := False;
      if Object.Epoch = Unsigned_64'Last then return; end if;
      Object.Epoch := Object.Epoch + 1;
      --  The page's padding is part of what it validates.
      if Value.Padding /= [1 .. Padding_Length => 0] then
         return;
      end if;
      if Value.Used_Cells not in 1 .. Unsigned_32 (Maximum_Cells) or else
        Value.Used_Bytes > Unsigned_32 (Maximum_Text_Bytes)
      then return; end if;
      declare
         Cells : constant Positive := Positive (Value.Used_Cells);
         Bytes : constant Natural := Natural (Value.Used_Bytes);
      begin
         if Cells > Object.Cell_Room or else Bytes > Object.Text_Room then
            return;
         end if;
         for I in Cells + 1 .. Maximum_Cells loop
            if Value.Cells (I) /= Unit_Cell then return; end if;
         end loop;
         for I in Bytes + 1 .. Maximum_Text_Bytes loop
            if Value.Text (I) /= Character'Val (0) then return; end if;
         end loop;
         Object.Value.Schema := Value.Schema;
         Object.Value.Version := Value.Version;
         Object.Value.Used_Cells := Value.Used_Cells;
         Object.Value.Used_Bytes := Value.Used_Bytes;
         Object.Value.Reserved := Value.Reserved;
         Object.Value.Cells (1 .. Cells) := Value.Cells (1 .. Cells);
         Object.Value.Text (1 .. Bytes) := Value.Text (1 .. Bytes);
      end;
      Validate_And_Index (Object, Contract, Accepted);
   end Capture;

   procedure Capture
     (Object : in out Sized_Snapshot; Contract : Binding; Value : Holders.Holder; Accepted : out Boolean)
   is
      procedure Take (Held : Sized_Image);
      procedure Take (Held : Sized_Image) is
      begin
         Capture (Object, Contract, Held, Accepted);
      end Take;
      procedure Take_Held is new Holders.Inspect (Take);
   begin
      Accepted := False;
      Take_Held (Value);
   end Capture;

   procedure Capture_Local
     (Object : in out Sized_Snapshot; Local_Types : Types.Registry;
      Kind : Types.Type_Reference; Value : Image; Accepted : out Boolean)
   is
      Local_Contract : constant Binding :=
        (Local_Types, Kind, No_Schema, Persistable (Local_Types, Kind));
   begin
      -- This private binding never leaves the snapshot. Public Bind still
      -- rejects No_Schema, as do all approved IPC schema admission paths.
      Capture (Object, Local_Contract, Value, Accepted);
   end Capture_Local;

   --  (Capture keeps Used within the rooms and every entry's subtree and
   --  text within them; these cheap checks let each reader rely on it.)
   function Is_Valid (Object : Sized_Snapshot; Position : Cursor) return Boolean is
     (Object.Ready and then Position.Epoch = Object.Epoch and then
      Object.Used <= Object.Cell_Room and then
      Position.Position in 1 .. Object.Used and then
      Object.Entries (Position.Position).Kind /= Invalid_Type and then
      Object.Entries (Position.Position).Last >= Position.Position and then
      Object.Entries (Position.Position).Last <= Object.Used and then
      Object.Entries (Position.Position).Text_Last <= Object.Text_Room);
   function Root (Object : Sized_Snapshot) return Cursor is
     (if Object.Ready then (Object.Epoch, 1) else No_Value);
   function Cells_Used (Object : Sized_Snapshot) return Cell_Room_Count is
     (if Object.Ready then Object.Used else 0);
   function At_Cell (Object : Sized_Snapshot; Position : Positive) return Cursor is
     (if Object.Ready and then Position <= Object.Used then (Object.Epoch, Position) else No_Value);
   function Type_Of (Object : Sized_Snapshot; Position : Cursor) return Type_Reference is
     (if Is_Valid (Object, Position) then Object.Entries (Position.Position).Kind else Invalid_Type);
   function Local_Type
     (Object : Sized_Snapshot; Position : Cursor; Local_Types : Types.Registry) return Type_Reference is
     (if Is_Valid (Object, Position) then CCL.Types.Correspondence.Resolve
        (Object.Contract.Types, Type_Of (Object, Position), Local_Types)
      else Invalid_Type);
   function Describe (Object : Sized_Snapshot; Position : Cursor) return Types.Description is
     (Types.Describe (Object.Contract.Types, Type_Of (Object, Position)));
   function Field
     (Object : Sized_Snapshot; Position : Cursor; Index : Component_Index) return Cursor
   is
      D : constant Types.Description := Describe (Object, Position);
      Previous : Position_Count := Position.Position;
   begin
      if not Is_Valid (Object, Position) or else D.Form /= Product or else Index > D.Count then
         return No_Value;
      end if;
      for P in 1 .. Index loop
         if Previous >= Object.Entries (Position.Position).Last or else Previous >= Object.Used then
            return No_Value;
         end if;
         if P = Index then return (Object.Epoch, Previous + 1); end if;
         Previous := Object.Entries (Previous + 1).Last;
      end loop;
      return No_Value;
   end Field;
   function Length (Object : Sized_Snapshot; Position : Cursor) return Element_Count is
     (if Is_Valid (Object, Position) and then Describe (Object, Position).Form = Sequence and then
        Object.Value.Cells (Position.Position).First <= Unsigned_64 (VALUE_CELL_CEILING)
      then Element_Count (Object.Value.Cells (Position.Position).First) else 0);
   function First_Element (Object : Sized_Snapshot; Position : Cursor) return Cursor is
     (if Length (Object, Position) > 0 and then Position.Position < Object.Entries (Position.Position).Last
      then (Object.Epoch, Position.Position + 1) else No_Value);
   function Next_Element (Object : Sized_Snapshot; Position, Item : Cursor) return Cursor is
     (if Is_Valid (Object, Position) and then Describe (Object, Position).Form = Sequence and then
        Is_Valid (Object, Item) and then Item.Position > Position.Position and then
        Object.Entries (Item.Position).Last < Object.Entries (Position.Position).Last
      then (Object.Epoch, Object.Entries (Item.Position).Last + 1) else No_Value);
   function Element
     (Object : Sized_Snapshot; Position : Cursor; Index : Positive) return Cursor
   is
      Previous : Position_Count := Position.Position;
   begin
      if not Is_Valid (Object, Position) or else Index > Length (Object, Position) then
         return No_Value;
      end if;
      --  Like Field: step over the earlier elements' subtrees.
      for E in 1 .. Index loop
         if Previous >= Object.Entries (Position.Position).Last or else Previous >= Object.Used then
            return No_Value;
         end if;
         if E = Index then return (Object.Epoch, Previous + 1); end if;
         Previous := Object.Entries (Previous + 1).Last;
      end loop;
      return No_Value;
   end Element;
   function Payload (Object : Sized_Snapshot; Position : Cursor) return Cursor is
     (if Is_Valid (Object, Position) and then Describe (Object, Position).Form = Sum and then
        Position.Position < Object.Entries (Position.Position).Last
      then (Object.Epoch, Position.Position + 1) else No_Value);
   function Alternative (Object : Sized_Snapshot; Position : Cursor) return Component_Count is
     (if Is_Valid (Object, Position) then Object.Entries (Position.Position).Choice else 0);
   function Scalar (Object : Sized_Snapshot; Position : Cursor) return Cell is
     (if Is_Valid (Object, Position) and then
        (Type_Of (Object, Position) in Integer_Type | Boolean_Type | Character_Type | Unit_Type or else
         Types.Is_Range (Object.Contract.Types, Type_Of (Object, Position)))
      then Object.Value.Cells (Position.Position) else Unit_Cell);
   procedure Append_Value
     (Object : Sized_Snapshot; Position : Cursor; Value : in out Image;
      Result : out Build_Result)
   is
   begin
      Result := Invalid_Image;
      if not Is_Valid (Object, Position) then return; end if;
      for I in Position.Position .. Object.Entries (Position.Position).Last loop
         if Object.Entries (I).Text_Last > Object.Text_Room then
            Result := Invalid_Image;
            return;
         elsif Object.Entries (I).Kind = String_Type then
            Append_Text (Value,
              Object.Value.Text (Object.Entries (I).Text_First .. Object.Entries (I).Text_Last), Result);
         else
            Append (Value, Object.Value.Cells (I), Result);
         end if;
         if Result /= Added then return; end if;
      end loop;
   end Append_Value;

   procedure Append_Value
     (Object : Sized_Snapshot; Position : Cursor; Value : in out Sized_Image;
      Result : out Build_Result)
   is
   begin
      Result := Invalid_Image;
      if not Is_Valid (Object, Position) then return; end if;
      for I in Position.Position .. Object.Entries (Position.Position).Last loop
         if Object.Entries (I).Text_Last > Object.Text_Room then
            Result := Invalid_Image;
            return;
         elsif Object.Entries (I).Kind = String_Type then
            Append_Text (Value,
              Object.Value.Text (Object.Entries (I).Text_First .. Object.Entries (I).Text_Last), Result);
         else
            Append (Value, Object.Value.Cells (I), Result);
         end if;
         if Result /= Added then return; end if;
      end loop;
   end Append_Value;

   procedure Copy_Value
     (Object : Sized_Snapshot; Position : Cursor; Target : Binding;
      Value : out Image; Accepted : out Boolean)
   is
      Built : Build_Result;
   begin
      Value := Empty (Target);
      Accepted := False;
      if not Is_Valid (Object, Position) or else not Is_Bound (Target) or else
        Local_Type (Object, Position, Target.Types) /= Target.Root
      then return; end if;
      Append_Value (Object, Position, Value, Built);
      Accepted := Built = Added and then Validate (Value, Target);
      if not Accepted then Value := Empty (Target); end if;
   end Copy_Value;

   function Text (Object : Sized_Snapshot; Position : Cursor) return String is
     (if Is_Valid (Object, Position) and then Type_Of (Object, Position) = String_Type then
        Object.Value.Text (Object.Entries (Position.Position).Text_First .. Object.Entries (Position.Position).Text_Last)
      else "");

   function Text_Length (Object : Sized_Snapshot; Position : Cursor) return Text_Size is
     (if Is_Valid (Object, Position) and then Type_Of (Object, Position) = String_Type and then
         Object.Entries (Position.Position).Text_Last >= Object.Entries (Position.Position).Text_First
      then Object.Entries (Position.Position).Text_Last - Object.Entries (Position.Position).Text_First + 1
      else 0);

   procedure Copy_Text
     (Object : Sized_Snapshot; Position : Cursor; Target : out String; Accepted : out Boolean) is
   begin
      Accepted := Is_Valid (Object, Position) and then Type_Of (Object, Position) = String_Type and then
        Target'Length = Text_Length (Object, Position);
      if Accepted then Target := Text (Object, Position);
      else Target := [others => Character'Val (0)];
      end if;
   end Copy_Text;

   procedure Read_Text
     (Object : Sized_Snapshot; Position : Cursor; Index : Positive;
      Value : out Character; Accepted : out Boolean) is
   begin
      Accepted := Index <= Text_Length (Object, Position);
      Value := Character'Val (0);
      if Accepted then
         Value := Object.Value.Text (Object.Entries (Position.Position).Text_First + (Index - 1));
      end if;
   end Read_Text;
end CCL.Objects.Views;
