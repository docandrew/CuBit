pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Handles.Startup;
with CuBit.Messages;
with CuBit.Startup_Tables;

package body CuBit.Handles.Memory_Objects is

   package K renames CuBit.Handles.Kernel;

   function Valid (Item : Memory) return Boolean is (Capability_ABI.Is_Handle_Word (Item.Word));

   function Own_Process return Process is
     (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text));

   --  A reply's outcome word as an Outcome; a word that is none (a kernel
   --  that does not know the call) reads as Unknown_Operation.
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

   --  One Call on Word with Length request words.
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
      --  A kernel object answers at once; the deadline is the Call's own.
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
                    Item : out Memory) return ABI.Outcome is
      Outcome : ABI.Outcome;
      Reply : CuBit.Messages.Message;
   begin
      Ask (K.Word (Self), ABI.Create_Label, ABI.Create_Words, Pages,
           ABI.Right_Read + (if Writable then ABI.Right_Write else 0), 0, Outcome, Reply);
      Item := (if ABI."=" (Outcome, ABI.Done) then (Word => Reply.words (ABI.Value_Word))
               else No_Memory);
      return Outcome;
   end Create;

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
