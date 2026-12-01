pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Messages;
with CuBit.Startup_State;

package body CuBit.Handles.Memory_Objects is

   package K renames CuBit.Handles.Kernel;

   Registered_Self_Word : Unsigned_64 := Capability_ABI.No_Handle with Atomic;

   procedure Use_Self_Process (Authority : Process) is
   begin
      if Valid (Authority) then
         Registered_Self_Word := K.Word (Authority);
      end if;
   end Use_Self_Process;

   function Valid (Item : Memory) return Boolean is (Capability_ABI.Is_Handle_Word (Item.Word));

   function Own_Process return Process is
      Self_Word : constant Unsigned_64 := Registered_Self_Word;
   begin
      if Capability_ABI.Is_Handle_Word (Self_Word) then
         return K.To_Process (Self_Word);
      end if;
      return K.To_Process (CuBit.Startup_State.Self_Process);
   end Own_Process;

   function To_Outcome (W : Unsigned_64) return ABI.Outcome;
   function To_Outcome (W : Unsigned_64) return ABI.Outcome is
   begin
      for O in ABI.Outcome loop
         if ABI.Outcome_Word_Of (O) = W then
            return O;
         end if;
      end loop;
      return ABI.Unknown_Operation;
   end To_Outcome;

   procedure Ask (Word, Label : Unsigned_64; Length : Natural;
                  W0, W1, W2 : Unsigned_64;
                  Outcome : out ABI.Outcome; Reply : out CuBit.Messages.Message);
   procedure Ask (Word, Label : Unsigned_64; Length : Natural;
                  W0, W1, W2 : Unsigned_64;
                  Outcome : out ABI.Outcome; Reply : out CuBit.Messages.Message) is
      Status : Unsigned_64;
   begin
      Reply := CuBit.Messages.NULL_MESSAGE;
      Reply.tag.label := Unsigned_32 (Label);
      Reply.tag.length := Unsigned_8 (Length);
      Reply.words := [W0, W1, W2, 0];
      Status := K.Call (K.Call_Endpoint, Word,
                        Unsigned_64 (System.Storage_Elements.To_Integer (Reply'Address)),
                        0, CuBit.Messages.Wait_Forever);
      if Status = 0 or else Status = Unsigned_64'Last
        or else Natural (Reply.tag.length) /= ABI.Reply_Words
      then
         Outcome := ABI.Unknown_Operation;
      else
         Outcome := To_Outcome (Reply.words (ABI.Outcome_Word));
      end if;
   end Ask;

   function Create (Self : Process; Pages : ABI.Page_Count; Writable : Boolean;
                    Item : out Memory; Grant : Boolean := False) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
      Rights_Word : constant Unsigned_64 :=
        ABI.Right_Read
        + (if Writable then ABI.Right_Write else 0)
        + (if Grant then ABI.Right_Grant else 0);
   begin
      Ask (K.Word (Self), ABI.Create_Label, ABI.Create_Words, Pages,
           Rights_Word, 0, Outcome, Reply);
      Item := (if ABI."=" (Outcome, ABI.Done) then (Word => Reply.words (ABI.Value_Word))
               else No_Memory);
      return Outcome;
   end Create;

   function Wrap_Owned (Self : Process; Base : System.Address; Pages : ABI.Page_Count;
                        Writable : Boolean; Item : out Memory; Grant : Boolean := False)
     return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
      Rights_Word : constant Unsigned_64 :=
        ABI.Right_Read
        + (if Writable then ABI.Right_Write else 0)
        + (if Grant then ABI.Right_Grant else 0);
      Base_Word : constant Unsigned_64 :=
        Unsigned_64 (System.Storage_Elements.To_Integer (Base));
   begin
      Ask (K.Word (Self), ABI.Wrap_Owned_Label, ABI.Create_Words, Pages,
           Rights_Word, Base_Word, Outcome, Reply);
      Item := (if ABI."=" (Outcome, ABI.Done) then (Word => Reply.words (ABI.Value_Word))
               else No_Memory);
      return Outcome;
   end Wrap_Owned;

   function Page_Count_Of (Item : Memory) return Unsigned_64 is
      Desc : Description;
   begin
      if not Valid (Item) then
         return 0;
      end if;
      if ABI."/=" (Describe (Item, ABI.Handle_View, Desc), ABI.Done) then
         return 0;
      end if;
      if (Desc.Flags and ABI.Describe_Current) = 0 then
         return 0;
      end if;
      return Desc.Value and (2 ** ABI.Half_Bits - 1);
   end Page_Count_Of;

   function Map (Item : Memory; Writable : Boolean; Address : out System.Address)
     return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
      Mode : constant Unsigned_64 :=
        (if Writable then ABI.Map_Read_Write else ABI.Map_Read);
   begin
      Ask (Item.Word, ABI.Map_Label, ABI.Map_Words, Mode, 0, 0, Outcome, Reply);
      if ABI."=" (Outcome, ABI.Done) then
         Address := System.Storage_Elements.To_Address
           (System.Storage_Elements.Integer_Address (Reply.words (ABI.Value_Word)));
      else
         Address := System.Null_Address;
      end if;
      return Outcome;
   end Map;

   function Unmap (Item : Memory) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (Item.Word, ABI.Unmap_Label, ABI.Unmap_Words, 0, 0, 0, Outcome, Reply);
      return Outcome;
   end Unmap;

   function Adopt (Item : Memory) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (Item.Word, ABI.Adopt_Label, ABI.Adopt_Words, 0, 0, 0, Outcome, Reply);
      return Outcome;
   end Adopt;

   function Unadopt (Item : Memory) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (Item.Word, ABI.Unadopt_Label, ABI.Unadopt_Words, 0, 0, 0, Outcome, Reply);
      return Outcome;
   end Unadopt;

   function Revoke (Item : Memory) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (Item.Word, ABI.Revoke_Label, ABI.Revoke_Words, 0, 0, 0, Outcome, Reply);
      return Outcome;
   end Revoke;

   function Copy (Item : Memory; Kept : Rights) return Derivation is
     (Make (Capability_ABI.Memory, Item.Word, Kept, 0, 0, 0, 0));

   function From_Word (Word : Unsigned_64) return Memory is
     ((Word => Word));

   function Describe (Item : Memory; View : Unsigned_64; Result : out Description)
     return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (Item.Word, ABI.Describe_Label, ABI.Describe_Words, View, 0, 0, Outcome, Reply);
      Result := (Value   => Reply.words (ABI.Value_Word),
                 Mapping => Reply.words (ABI.Mapping_Word),
                 Flags   => Reply.words (ABI.Flags_Word));
      return Outcome;
   end Describe;

   function Close (Item : Memory) return Boolean is (K.Call (K.Close_Handle, Item.Word) = 0);

   function Word_Of (Item : Memory) return Unsigned_64 is (Item.Word);

end CuBit.Handles.Memory_Objects;
