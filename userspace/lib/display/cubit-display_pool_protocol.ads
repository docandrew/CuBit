pragma Ada_2022;
with CuBit.Display_Protocol;
package CuBit.Display_Pool_Protocol with Pure, SPARK_Mode is
   package D renames CuBit.Display_Protocol;
   use type D.Wire_Message;
   subtype Buffer_Slot is Positive range 1 .. 3;
   -- 090D/090E belong to output discovery; keep its namespace disjoint.
   Attach_Buffer : constant := 16#0910#;
   Open_Session : constant := 16#0911#;
   Submit_Frame : constant := 16#0912#;
   -- UI-020: the compositor composes straight into the backend's scanout
   -- buffers. The request is an attachment of the slot's one-page damage
   -- record (the client's own grant, as Attach_Buffer); the reply lends
   -- the backend's buffer for that slot: its grant (owned by the GPU
   -- driver, made for the requester) and layout, and whether that buffer
   -- is the one on screen now (never a frame's first target).
   Lend_Buffer : constant := 16#0913#;
   --  0914/0915 belong to CuBit.Output_Modes (Watch / Set_Mode).
   Get_Scanout_Token : constant := 16#0916#;
   -- Fixed three-slot registration, immutable throughout a presentation session.
   -- Flags carry the pool-local slot; Reserved retains Display output routing.
   -- Decode only normalized output-zero messages, as the existing protocol does.
   type Attachment is record
      Buffer : Buffer_Slot;
      Source : D.Attachment_Request;
   end record;
   type Attachment_Result (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Attachment;
         when False => null;
      end case;
   end record;
   function Encode (Item : Attachment) return D.Wire_Message
     with Pre => D.DP.Valid_Layout (Item.Source.Layout);
   function Decode_Attachment (Wire : D.Wire_Message) return Attachment_Result;
   function Encode_Lend_Request (Item : Attachment) return D.Wire_Message
     with Pre => D.DP.Valid_Layout (Item.Source.Layout);
   function Decode_Lend_Request (Wire : D.Wire_Message) return Attachment_Result;
   type Loan is record
      Buffer : Buffer_Slot;
      Source : D.Attachment_Request;
      On_Screen : Boolean;
   end record;
   type Loan_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Loan;
         when False => null;
      end case;
   end record;
   function Encode (Item : Loan) return D.Wire_Message
     with Pre => D.DP.Valid_Layout (Item.Source.Layout);
   function Decode_Loan (Wire : D.Wire_Message) return Loan_Decoding;
   function Encode_Open return D.Wire_Message is
     (Label => Open_Session, Length => 4, others => <>);
   function Valid_Open (Wire : D.Wire_Message) return Boolean is (Wire = Encode_Open);
   type Frame is record
      Buffer : Buffer_Slot;
      Request : D.Frame_Request;
      Zero_Copy : Boolean := False;
   end record;
   type Frame_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Frame;
         when False => null;
      end case;
   end record;
   function Encode (Item : Frame) return D.Wire_Message;
   function Decode_Frame (Wire : D.Wire_Message) return Frame_Decoding;
   type Completion is record
      Buffer : Buffer_Slot;
      Result : D.Frame_Result;
   end record;
   type Completion_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Completion;
         when False => null;
      end case;
   end record;
   function Encode (Item : Completion) return D.Wire_Message;
   function Decode_Completion (Wire : D.Wire_Message) return Completion_Decoding;
end CuBit.Display_Pool_Protocol;
