pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

--  Application -> compositor protocol. No IPC, addresses, allocation or
--  toolkit dependencies: native clients, the service and tests share a codec.
package CuBit.Desktop_Protocol with SPARK_Mode, Pure is
   type Operation is
     (Hello, Goodbye, Get_Information, Create_Surface, Destroy_Surface,
      Present_Surface, Resize_Surface, Attach_Buffer, Set_Pointer_Cursor,
      Poll_Input, Wait_Input, Set_Window_Limits, Set_Window_Title,
      Append_Window_Title, Get_Appearance);
   for Operation use
     (Hello => 16#0800#, Goodbye => 16#0801#, Get_Information => 16#0802#,
      Create_Surface => 16#0810#, Destroy_Surface => 16#0811#,
      Present_Surface => 16#0812#, Resize_Surface => 16#0813#,
      Attach_Buffer => 16#0814#, Set_Pointer_Cursor => 16#0815#,
      Poll_Input => 16#0821#, Wait_Input => 16#0822#,
      Set_Window_Limits => 16#0841#, Set_Window_Title => 16#0842#,
      Append_Window_Title => 16#0843#, Get_Appearance => 16#0850#);
   function Code (Item : Operation) return Unsigned_32 is
     (Operation'Enum_Rep (Item));
   type Operation_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Operation;
         when False => null;
      end case;
   end record;
   function Decode_Operation (Label : Unsigned_32) return Operation_Decoding;

   type Status_Code is
     (Success, Denied, Bad_Object, Bad_State, Invalid_Request, Unsupported,
      Resources_Exhausted);
   for Status_Code use
     (Success => 0, Denied => 1, Bad_Object => 2, Bad_State => 3,
      Invalid_Request => 4, Unsupported => 5, Resources_Exhausted => 6);
   type Payload is array (Natural range 0 .. 3) of Unsigned_64;
   --  A tag's protocol flags (the low nibble of its flag byte; the IPC
   --  layer's nibble never reaches a protocol decoder).
   type Protocol_Flags is mod 2 ** 4;

   type Wire_Message is record
      Label : Unsigned_32 := 0;
      Length : Unsigned_8 := 0;
      Flags : Protocol_Flags := 0;  --  the tag's protocol nibble
      Reserved : Unsigned_16 := 0;
      Words : Payload := [others => 0];
   end record;

   --  A name alone confers no authority. Resolve against kernel-authenticated
   --  caller identity and service-owned object state before every operation.
   type Surface_Name is new Unsigned_64;
   subtype Live_Surface_Name is Surface_Name range 1 .. Surface_Name'Last;
   type Pixel_Coordinate is range 0 .. 65_535;
   type Pixel_Extent is range 0 .. 65_535;
   subtype Positive_Extent is Pixel_Extent range 1 .. Pixel_Extent'Last;
   type Surface_Kind is (Plain_Surface, Shell_Surface, Window_Surface);
   for Surface_Kind use (Plain_Surface => 0, Shell_Surface => 1,
     Window_Surface => 2);

   type Protocol_Revision is record
      Major, Minor : Unsigned_32;
   end record;
   Current_Revision : constant Protocol_Revision := (0, 1);
   type Hello_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Revision : Protocol_Revision;
         when False => null;
      end case;
   end record;
   function Decode_Hello (Wire : Wire_Message) return Hello_Decoding;
   function Encode_Hello (Revision : Protocol_Revision) return Wire_Message;
   subtype Empty_Session_Operation is Operation
     with Static_Predicate => Empty_Session_Operation in
       Goodbye | Get_Information;
   function Valid_Empty_Request
     (Wire : Wire_Message; Kind : Empty_Session_Operation) return Boolean;
   function Encode_Empty_Request (Kind : Empty_Session_Operation)
      return Wire_Message;

   type Session_Identifier is new Unsigned_64 range 1 .. Unsigned_64'Last;
   type Surface_Capacity is range 1 .. 65_535;
   --  Informational compositor/session identifier and shared table capacity.
   --  Neither identifies authority, reserves objects, or installs a session.
   type Hello_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success =>
            Session : Session_Identifier;
            Capacity : Surface_Capacity;
         when others => null;
      end case;
   end record;
   function Decode_Hello_Result (Wire : Wire_Message) return Hello_Result;
   function Encode_Hello_Result (Item : Hello_Result) return Wire_Message;
   type Pixel_Format is (BGRA_8888);
   for Pixel_Format use (BGRA_8888 => 1);
   subtype Display_Scale is Unsigned_32 range 1 .. Unsigned_32'Last;
   Unit_Scale : constant Display_Scale := 2 ** 16;
   type Information_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success =>
            Width, Height : Positive_Extent;
            Format : Pixel_Format;
            Scale : Display_Scale;
         when others => null;
      end case;
   end record;
   function Decode_Information_Result (Wire : Wire_Message)
      return Information_Result;
   function Encode_Information_Result (Item : Information_Result)
      return Wire_Message;

   subtype Input_Operation is Operation range Poll_Input .. Wait_Input;
   type Input_Request (Kind : Input_Operation := Poll_Input) is record
      Surface : Live_Surface_Name := 1;
      After_Serial : Unsigned_64 := 0;
      case Kind is
         when Wait_Input => Deadline : Unsigned_64 := 0;
         when Poll_Input => null;
      end case;
   end record;
   type Input_Request_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Input_Request;
         when False => null;
      end case;
   end record;
   function Decode_Input_Request (Wire : Wire_Message)
      return Input_Request_Decoding;
   function Encode_Input_Request (Item : Input_Request) return Wire_Message;

   type Input_Event_Kind is
     (No_Input, Key_Pressed, Key_Released, Pointer_Moved, Pointer_Pressed,
      Pointer_Released, Text_Entered, Wheel_Turned, Surface_Configured,
      Input_Resynchronized, Close_Requested);
   for Input_Event_Kind use
     (No_Input => 0, Key_Pressed => 1, Key_Released => 2, Pointer_Moved => 3,
      Pointer_Pressed => 4, Pointer_Released => 5, Text_Entered => 6,
      Wheel_Turned => 7, Surface_Configured => 8,
      Input_Resynchronized => 9, Close_Requested => 10);
   --  Checked event envelope. Packed words remain for the existing toolkit
   --  ABI; validity establishes their per-kind bounds before narrowing.
   type Input_Envelope is record
      Kind : Input_Event_Kind := No_Input;
      Serial, Payload0, Payload1 : Unsigned_64 := 0;
      More_Pending : Boolean := False;
   end record;
   More_Pending_Flag : constant Protocol_Flags := 1;
   --  USB HID Usage Tables v1.5 64-bit key and modifier wire payloads (UI-049,
   --  Packet 2b). Key events carry a packed 64-bit Key_Payload in Payload0
   --  (Usage_ID in bits 0..15, Usage_Page in bits 16..31, zero Reserved in
   --  bits 32..63) and a packed 64-bit Modifier_Payload in Payload1 (Shift..
   --  Scroll_Lock in bits 0..5, Super in bit 6 which Desktop NEVER sets toward
   --  apps, zero Reserved_Mods in bits 7..31, Repeat in bit 32 for Key_Pressed
   --  only, zero Reserved_High in bits 33..63).
   type HID_Page     is new Unsigned_16;
   type HID_Usage_ID is new Unsigned_16;

   HID_Page_Generic_Desktop : constant HID_Page := 16#0001#;
   HID_Page_Keyboard        : constant HID_Page := 16#0007#;
   HID_Page_Consumer        : constant HID_Page := 16#000C#;
   --  CuBit-defined Vendor Page for laptop/OS keys without a single universal
   --  USB HUT code. Every usage on this page is named in one table below.
   HID_Page_Vendor_CuBit    : constant HID_Page := 16#FF00#;

   CuBit_Usage_Mic_Mute        : constant HID_Usage_ID := 16#0001#;
   CuBit_Usage_Camera_Mute     : constant HID_Usage_ID := 16#0002#;
   CuBit_Usage_Airplane_Mode   : constant HID_Usage_ID := 16#0003#;
   CuBit_Usage_Touchpad_Toggle : constant HID_Usage_ID := 16#0004#;
   CuBit_Usage_Fn_Lock         : constant HID_Usage_ID := 16#0005#;
   CuBit_Usage_Privacy_Screen  : constant HID_Usage_ID := 16#0006#;
   CuBit_Usage_Screen_Snip     : constant HID_Usage_ID := 16#0007#;
   CuBit_Usage_Settings        : constant HID_Usage_ID := 16#0008#;
   CuBit_Usage_Emoji           : constant HID_Usage_ID := 16#0009#;
   CuBit_Usage_Assistant       : constant HID_Usage_ID := 16#000A#;

   type HID_Usage is record
      Usage_ID   : HID_Usage_ID := 0;
      Usage_Page : HID_Page     := 0;
   end record
     with Size => 32, Object_Size => 32,
          Bit_Order => System.Low_Order_First;
   for HID_Usage use record
      Usage_ID   at 0 range 0 .. 15;
      Usage_Page at 0 range 16 .. 31;
   end record;

   No_HID_Usage : constant HID_Usage := (Usage_ID => 0, Usage_Page => 0);

   type Key_Payload is record
      Usage    : HID_Usage   := No_HID_Usage;
      Reserved : Unsigned_32 := 0;
   end record
     with Size => 64, Object_Size => 64,
          Bit_Order => System.Low_Order_First;
   for Key_Payload use record
      Usage    at 0 range 0 .. 31;
      Reserved at 0 range 32 .. 63;
   end record;

   type Reserved_Mod_Bits  is mod 2 ** 25 with Size => 25;
   type Reserved_High_Bits is mod 2 ** 31 with Size => 31;

   type Modifier_Payload is record
      Shift         : Boolean            := False;
      Ctrl          : Boolean            := False;
      Alt           : Boolean            := False;
      Caps_Lock     : Boolean            := False;
      Num_Lock      : Boolean            := False;
      Scroll_Lock   : Boolean            := False;
      Super         : Boolean            := False;
      Reserved_Mods : Reserved_Mod_Bits  := 0;
      Repeat        : Boolean            := False;
      Reserved_High : Reserved_High_Bits := 0;
   end record
     with Size => 64, Object_Size => 64,
          Bit_Order => System.Low_Order_First;
   for Modifier_Payload use record
      Shift         at 0 range 0 .. 0;
      Ctrl          at 0 range 1 .. 1;
      Alt           at 0 range 2 .. 2;
      Caps_Lock     at 0 range 3 .. 3;
      Num_Lock      at 0 range 4 .. 4;
      Scroll_Lock   at 0 range 5 .. 5;
      Super         at 0 range 6 .. 6;
      Reserved_Mods at 0 range 7 .. 31;
      Repeat        at 0 range 32 .. 32;
      Reserved_High at 0 range 33 .. 63;
   end record;

   function Encode_Key_Payload (Item : Key_Payload) return Unsigned_64 is
     (Unsigned_64 (Item.Usage.Usage_ID)
      or Shift_Left (Unsigned_64 (Item.Usage.Usage_Page), 16)
      or Shift_Left (Unsigned_64 (Item.Reserved), 32));

   function Decode_Key_Payload (Word : Unsigned_64) return Key_Payload is
     ((Usage    => (Usage_ID   => HID_Usage_ID (Word and 16#FFFF#),
                    Usage_Page => HID_Page (Shift_Right (Word, 16) and 16#FFFF#)),
       Reserved => Unsigned_32 (Shift_Right (Word, 32))))
     with Post => Encode_Key_Payload (Decode_Key_Payload'Result) = Word;

   function Valid_HID_Usage (Usage : HID_Usage) return Boolean is
     (case Usage.Usage_Page is
         when HID_Page_Keyboard =>
           Usage.Usage_ID in
             16#0004# .. 16#0031# | 16#0033# .. 16#0065# |
             16#0067# .. 16#0073# | 16#0087# .. 16#008B# |
             16#00E0# .. 16#00E7#,
         when HID_Page_Generic_Desktop =>
           Usage.Usage_ID in
             16#0081# | 16#0082# | 16#0083# | 16#009B# | 16#00B5#,
         when HID_Page_Consumer =>
           Usage.Usage_ID in
             16#006F# | 16#0070# | 16#0079# | 16#007A# | 16#007C# |
             16#00B2# .. 16#00B8# | 16#00CD# | 16#00CF# |
             16#00E2# | 16#00E9# | 16#00EA# |
             16#0183# | 16#018A# | 16#0192# | 16#0194# | 16#019E# |
             16#0221# | 16#0223# .. 16#0227# | 16#022A#,
         when HID_Page_Vendor_CuBit =>
           Usage.Usage_ID in CuBit_Usage_Mic_Mute .. CuBit_Usage_Assistant,
         when others => False);

   function Valid_Key_Word (Word : Unsigned_64) return Boolean is
     (Decode_Key_Payload (Word).Reserved = 0
      and then Valid_HID_Usage (Decode_Key_Payload (Word).Usage));

   function Encode_Modifier_Payload (Item : Modifier_Payload) return Unsigned_64 is
     ((if Item.Shift then Unsigned_64 (1) else 0)
      or (if Item.Ctrl then Shift_Left (1, 1) else 0)
      or (if Item.Alt then Shift_Left (1, 2) else 0)
      or (if Item.Caps_Lock then Shift_Left (1, 3) else 0)
      or (if Item.Num_Lock then Shift_Left (1, 4) else 0)
      or (if Item.Scroll_Lock then Shift_Left (1, 5) else 0)
      or (if Item.Super then Shift_Left (1, 6) else 0)
      or Shift_Left (Unsigned_64 (Item.Reserved_Mods), 7)
      or (if Item.Repeat then Shift_Left (1, 32) else 0)
      or Shift_Left (Unsigned_64 (Item.Reserved_High), 33));

   function Decode_Modifier_Payload (Word : Unsigned_64) return Modifier_Payload is
     ((Shift         => (Word and 1) /= 0,
       Ctrl          => (Word and Shift_Left (1, 1)) /= 0,
       Alt           => (Word and Shift_Left (1, 2)) /= 0,
       Caps_Lock     => (Word and Shift_Left (1, 3)) /= 0,
       Num_Lock      => (Word and Shift_Left (1, 4)) /= 0,
       Scroll_Lock   => (Word and Shift_Left (1, 5)) /= 0,
       Super         => (Word and Shift_Left (1, 6)) /= 0,
       Reserved_Mods => Reserved_Mod_Bits (Shift_Right (Word, 7) and 16#01FF_FFFF#),
       Repeat        => (Word and Shift_Left (1, 32)) /= 0,
       Reserved_High => Reserved_High_Bits (Shift_Right (Word, 33))))
     with Post => Encode_Modifier_Payload (Decode_Modifier_Payload'Result) = Word;

   function Valid_App_Modifier_Word
     (Word : Unsigned_64; Allow_Repeat : Boolean) return Boolean
   is
     (not Decode_Modifier_Payload (Word).Super
      and then Decode_Modifier_Payload (Word).Reserved_Mods = 0
      and then Decode_Modifier_Payload (Word).Reserved_High = 0
      and then (Allow_Repeat or else not Decode_Modifier_Payload (Word).Repeat));

   --  Bits 0..5 (Shift, Ctrl, Alt, Caps_Lock, Num_Lock, Scroll_Lock); bit 6
   --  (Super) is never delivered to apps.
   Maximum_App_Modifiers : constant Unsigned_64 := 63;
   Key_Flags_Shift : constant := 32;
   Key_Repeat_Flag : constant Unsigned_64 := 2 ** Key_Flags_Shift;
   function Valid_Input_Envelope (Item : Input_Envelope) return Boolean is
     (case Item.Kind is
         when No_Input =>
           Item.Payload0 = 0 and Item.Payload1 = 0 and not Item.More_Pending,
         when Key_Pressed =>
           Valid_Key_Word (Item.Payload0) and
           Valid_App_Modifier_Word (Item.Payload1, Allow_Repeat => True),
         when Key_Released =>
           Valid_Key_Word (Item.Payload0) and
           Valid_App_Modifier_Word (Item.Payload1, Allow_Repeat => False),
         when Text_Entered =>
           Item.Payload0 <= 255 and Item.Payload1 in 0 | Key_Repeat_Flag,
         when Close_Requested => Item.Payload0 = 0 and Item.Payload1 = 0,
         when Surface_Configured =>
           Item.Payload0 <= Unsigned_64 (Pixel_Extent'Last) and
           Item.Payload1 <= Unsigned_64 (Pixel_Extent'Last),
         when Pointer_Moved | Pointer_Pressed | Pointer_Released |
              Wheel_Turned | Input_Resynchronized =>
           Item.Payload0 mod 2 ** 32 <= Unsigned_64 (Pixel_Coordinate'Last)
           and Item.Payload0 / 2 ** 32 <=
             Unsigned_64 (Pixel_Coordinate'Last) and
           (case Item.Kind is
               when Pointer_Moved | Pointer_Pressed | Pointer_Released =>
                 Item.Payload1 < 2 ** 32,
               when Input_Resynchronized =>
                 Item.Payload1 / 2 ** 32 <= Maximum_App_Modifiers,
               when others => True));
   type Input_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success => Value : Input_Envelope;
         when others => null;
      end case;
   end record;
   function Decode_Input_Result
     (Wire : Wire_Message; Expected : Input_Operation)
      return Input_Result
     with Post => (if Decode_Input_Result'Result.Status = Success then
       Valid_Input_Envelope (Decode_Input_Result'Result.Value));
   function Encode_Input_Reply (Kind : Input_Operation; Item : Input_Envelope)
      return Wire_Message with Pre => Valid_Input_Envelope (Item);

   --  Status-only acknowledgements: exact operation label, one status word,
   --  zero flags/reserved fields and zero unused words. Not a buffer fence.
   function Decode_Status (Wire : Wire_Message; Expected : Operation)
      return Status_Code;
   function Encode_Status (Kind : Operation; Status : Status_Code)
      return Wire_Message;

   type Destroy_Request is record
      Surface : Live_Surface_Name := 1;
   end record;
   type Destroy_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Destroy_Request;
         when False => null;
      end case;
   end record;
   function Decode_Destroy (Wire : Wire_Message) return Destroy_Decoding;
   function Encode_Destroy (Item : Destroy_Request) return Wire_Message;

   type Cursor_Style is
     (Default_Cursor, Text_Cursor, Horizontal_Resize_Cursor,
      Vertical_Resize_Cursor, Diagonal_Resize_Cursor);
   for Cursor_Style use
     (Default_Cursor => 0, Text_Cursor => 1, Horizontal_Resize_Cursor => 2,
      Vertical_Resize_Cursor => 3, Diagonal_Resize_Cursor => 4);
   type Cursor_Request is record
      Surface : Live_Surface_Name := 1;
      Style : Cursor_Style := Default_Cursor;
   end record;
   type Cursor_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Cursor_Request;
         when False => null;
      end case;
   end record;
   function Decode_Cursor (Wire : Wire_Message) return Cursor_Decoding;
   function Encode_Cursor (Item : Cursor_Request) return Wire_Message;

   --  Inline wire chunk: up to 23 UTF-8 bytes per message; clients send longer
   --  titles (up to Maximum_Window_Title bytes) with Set_Window_Title followed
   --  by Append_Window_Title chunks.
   Maximum_Window_Title : constant := 128;
   subtype Title_Length is Natural range 0 .. 23;
   type Inline_Title (Length : Title_Length := 0) is record
      Text : String (1 .. Length);
   end record;
   function Make_Title (Text : String) return Inline_Title;
   type Title_Request is record
      Surface : Live_Surface_Name := 1;
      Title : Inline_Title;
   end record;
   type Title_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Title_Request;
         when False => null;
      end case;
   end record;
   function Decode_Title (Wire : Wire_Message) return Title_Decoding;
   function Encode_Title (Item : Title_Request) return Wire_Message;
   function Decode_Title_Append (Wire : Wire_Message) return Title_Decoding;
   function Encode_Title_Append (Item : Title_Request) return Wire_Message;

   --  How a window's requested size is taken. Desktop_Sized: as a
   --  preference, the desktop's placement policy may open it larger (a
   --  share of the work area). Preferred_Size: the application declared
   --  the size it is designed for (a compact tool such as the
   --  Calculator); it opens at that size, cut only to fit the work area.
   type Window_Sizing is (Desktop_Sized, Preferred_Size);
   type Create_Request is record
      --  Zero requests compositor-selected size.
      Width, Height : Pixel_Extent := 0;
      Kind : Surface_Kind := Window_Surface;
      Sizing : Window_Sizing := Desktop_Sized;
   end record;
   type Create_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Create_Request;
         when False => null;
      end case;
   end record;
   function Decode_Create (Wire : Wire_Message) return Create_Decoding
     with Annotate => (GNATprove, Inline_For_Proof);
   function Encode_Create (Item : Create_Request) return Wire_Message
     with Post => Decode_Create (Encode_Create'Result).Valid and then
       Decode_Create (Encode_Create'Result).Value = Item;

   type Creation_Result (Status : Status_Code := Bad_State) is record
      case Status is
         when Success =>
            Surface : Live_Surface_Name;
            Width, Height : Positive_Extent;
            Serial : Unsigned_64 range 1 .. Unsigned_64'Last;
         when others => null;
      end case;
   end record;
   function Decode_Creation_Result (Wire : Wire_Message) return Creation_Result
     with Annotate => (GNATprove, Inline_For_Proof);
   --  Success: four words [name, width, height, serial]. Failure: two words
   --  [0, status]. A failure can NEVER be mistaken for a nonzero surface name.
   function Encode_Creation_Result (Item : Creation_Result) return Wire_Message
     with Post => (if Item.Status /= Success then
                     Encode_Creation_Result'Result.Words (0) = 0);

   type Rectangle is record
      X, Y : Pixel_Coordinate := 0;
      Width, Height : Pixel_Extent := 0;
   end record;

   type Resize_Request is record
      Surface : Live_Surface_Name := 1;
      Width, Height : Pixel_Extent := 0;
   end record;
   type Resize_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Resize_Request;
         when False => null;
      end case;
   end record;
   function Decode_Resize (Wire : Wire_Message) return Resize_Decoding;
   function Encode_Resize (Item : Resize_Request) return Wire_Message;
   type Resize_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success =>
            Width, Height : Pixel_Extent;
            Serial : Unsigned_64;
         when others => null;
      end case;
   end record;
   function Decode_Resize_Result (Wire : Wire_Message) return Resize_Result;
   function Encode_Resize_Result (Item : Resize_Result) return Wire_Message;

   type Window_Feature is
     (Decorated, Resizable, Minimizable, Maximizable, Closeable,
      Fullscreenable, Pointer_Capture, Fixed_Size, Graceful_Close);
   for Window_Feature use
     (Decorated => 1, Resizable => 2, Minimizable => 4, Maximizable => 8,
      Closeable => 16, Fullscreenable => 32, Pointer_Capture => 64,
      Fixed_Size => 128, Graceful_Close => 256);
   type Window_Features is array (Window_Feature) of Boolean;
   function Feature_Bits (Features : Window_Features) return Unsigned_64;
   type Window_Bounds is record
      Minimum_Width, Minimum_Height : Pixel_Extent := 0;
      --  Zero maximum means no application-supplied upper limit.
      Maximum_Width, Maximum_Height : Pixel_Extent := 0;
   end record;
   function Valid_Bounds (Bounds : Window_Bounds) return Boolean is
     ((Bounds.Maximum_Width = 0 or else
       Bounds.Maximum_Width >= Bounds.Minimum_Width) and then
      (Bounds.Maximum_Height = 0 or else
       Bounds.Maximum_Height >= Bounds.Minimum_Height));
   type Limits_Request is record
      Surface : Live_Surface_Name := 1;
      Bounds : Window_Bounds;
      Features : Window_Features := [others => False];
   end record;
   type Limits_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Limits_Request;
         when False => null;
      end case;
   end record;
   function Decode_Limits (Wire : Wire_Message) return Limits_Decoding
     with Post => (if Decode_Limits'Result.Valid then
       Valid_Bounds (Decode_Limits'Result.Value.Bounds));
   function Encode_Limits (Item : Limits_Request) return Wire_Message
     with Pre => Valid_Bounds (Item.Bounds);
   type Limits_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success => Bounds : Window_Bounds; Serial : Unsigned_64;
         when others => null;
      end case;
   end record;
   function Decode_Limits_Result (Wire : Wire_Message) return Limits_Result;
   function Encode_Limits_Result (Item : Limits_Result) return Wire_Message
     with Pre => (if Item.Status = Success then Valid_Bounds (Item.Bounds));
   type Damage_Mode is (Whole_Surface, Damaged_Rectangle);
   type Present_Request is record
      Surface : Live_Surface_Name := 1;
      Area : Rectangle;
   end record;
   --  Both zero extents at origin mean Whole_Surface. Mixed zero extents and
   --  empty rectangles at another origin are invalid, not full damage.
   function Mode (Item : Present_Request) return Damage_Mode is
     (if Item.Area.Width = 0 and Item.Area.Height = 0 then Whole_Surface
       else Damaged_Rectangle);
   function Valid_Damage (Area : Rectangle) return Boolean is
     ((Area.Width > 0 and Area.Height > 0) or else
      (Area.Width = 0 and Area.Height = 0 and Area.X = 0 and Area.Y = 0));
   type Present_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Present_Request;
         when False => null;
      end case;
   end record;
   function Decode_Present (Wire : Wire_Message) return Present_Decoding
     with Annotate => (GNATprove, Inline_For_Proof);
   function Encode_Present (Item : Present_Request) return Wire_Message
     with Pre => Valid_Damage (Item.Area);

   --  Fixed BGRA8888 attachment. Other formats need explicit schema support.
   --  A buffer's owner pays for it from its own memory quota when it
   --  allocates; attaching transfers a CAP_MEMORY handle covering it.
   Maximum_Buffer_Bytes : constant := 2 ** 26 * 4096;
   --  Bytes per row; Valid_Layout bounds the whole buffer.
   subtype Buffer_Pitch is Natural;
   type Buffer_Layout is record
      Width, Height : Positive_Extent := 1;
      Pitch : Buffer_Pitch := 4;
   end record;
   function Byte_Length (Layout : Buffer_Layout) return Unsigned_64 is
     (Unsigned_64 (Layout.Pitch) * Unsigned_64 (Layout.Height));
   function Valid_Layout (Layout : Buffer_Layout) return Boolean is
     (Layout.Pitch >= Natural (Layout.Width) * 4 and then
      Long_Long_Integer (Layout.Pitch) <=
        Maximum_Buffer_Bytes / Long_Long_Integer (Layout.Height));
   type Attachment_Request is record
      Surface : Live_Surface_Name := 1;
      Buffer_Id : Unsigned_64 := 1;
      Layout : Buffer_Layout;
   end record;
   type Attachment_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Attachment_Request;
         when False => null;
      end case;
   end record;
   function Decode_Attachment (Wire : Wire_Message)
      return Attachment_Decoding
     with Post => (if Decode_Attachment'Result.Valid then
       Valid_Layout (Decode_Attachment'Result.Value.Layout));
   function Encode_Attachment (Item : Attachment_Request) return Wire_Message
     with Pre => Valid_Layout (Item.Layout);

   function Clip (Area : Rectangle; Width, Height : Natural) return Rectangle
     with Post => Natural (Clip'Result.X) <= Width and then
       Natural (Clip'Result.Y) <= Height and then
       Natural (Clip'Result.Width) <= Width - Natural (Clip'Result.X) and then
       Natural (Clip'Result.Height) <=
         Height - Natural (Clip'Result.Y) and then
       Clip'Result.Width <= Area.Width and then
       Clip'Result.Height <= Area.Height;

   function Surface_Access
     (Exists : Boolean; Owner, Caller : Unsigned_64) return Status_Code
     with Post =>
       (Surface_Access'Result = Success) =
         (Exists and Owner = Caller and Caller /= 0);
end CuBit.Desktop_Protocol;
