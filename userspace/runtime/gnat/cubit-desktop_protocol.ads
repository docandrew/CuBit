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
      Append_Window_Title, Configure_Layer, Set_Input_Regions,
      Report_Text_Input, Inject_Input_Method, Query_Input_Method,
      Get_Appearance, Post_Notification, Set_Taskbar_Item,
      Set_Deskbar_Widget, Clear_Deskbar_Widget);
   for Operation use
     (Hello => 16#0800#, Goodbye => 16#0801#, Get_Information => 16#0802#,
      Create_Surface => 16#0810#, Destroy_Surface => 16#0811#,
      Present_Surface => 16#0812#, Resize_Surface => 16#0813#,
      Attach_Buffer => 16#0814#, Set_Pointer_Cursor => 16#0815#,
      Poll_Input => 16#0821#, Wait_Input => 16#0822#,
      Set_Window_Limits => 16#0841#, Set_Window_Title => 16#0842#,
      Append_Window_Title => 16#0843#, Configure_Layer => 16#0844#,
      Set_Input_Regions => 16#0845#, Report_Text_Input => 16#0846#,
      Inject_Input_Method => 16#0847#, Query_Input_Method => 16#0848#,
      Get_Appearance => 16#0850#, Post_Notification => 16#0851#,
      Set_Taskbar_Item => 16#0852#,
      Set_Deskbar_Widget => 16#0853#, Clear_Deskbar_Widget => 16#0854#);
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
           Item.Payload0 <= 16#10_FFFF#
           and then Item.Payload0 not in 16#D800# .. 16#DFFF#
           and then Item.Payload1 in 0 | Key_Repeat_Flag,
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
               when Pointer_Moved | Pointer_Pressed | Pointer_Released |
                    Input_Resynchronized =>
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

   --  Window-scoped status snapshot. Words 1 and 2 carry a zero-padded
   --  12-byte catalog name and a 32-bit reading. The final word carries
   --  two RGB colours and the compact badge options. A blank name clears.
   subtype Taskbar_Length is Natural range 0 .. 12;
   type Taskbar_Kind is (Bare, Unread, Percent, Unknown_Percent, Symbol, Dot);
   subtype RGB24 is Unsigned_32 range 0 .. 16#FF_FFFF#;
   type Taskbar_Request is record
      Surface : Live_Surface_Name := 1;
      Name : String (1 .. Taskbar_Length'Last) := [others => ASCII.NUL];
      Length : Taskbar_Length := 0;
      Kind : Taskbar_Kind := Bare;
      Value : Natural := 0;
      Anchor : Natural range 0 .. 4 := 1;
      Limit : Positive range 1 .. 99 := 99;
      Omit : Boolean := False;
      Fill : RGB24 := 16#D51A36#;
      Ink : RGB24 := 16#FFFFFF#;
   end record;
   type Taskbar_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Taskbar_Request;
         when False => null;
      end case;
   end record;
   function Valid_Taskbar (Item : Taskbar_Request) return Boolean is
     ((for all I in Item.Name'Range =>
        (if I <= Item.Length then Item.Name (I) in 'a' .. 'z' | '0' .. '9' | '-'
         else Item.Name (I) = ASCII.NUL))
      and (Item.Length > 0 or Item.Kind = Bare)
      and (case Item.Kind is
              when Bare | Dot | Unknown_Percent => Item.Value = 0,
              when Symbol => Item.Value in 33 .. 126,
              when Percent => Item.Value <= 100,
              when Unread => True));
   function Encode_Taskbar (Item : Taskbar_Request) return Wire_Message
     with Pre => Valid_Taskbar (Item);
   function Decode_Taskbar (Wire : Wire_Message) return Taskbar_Decoding;

   type Cursor_Style is
     (Default_Cursor, Text_Cursor, Horizontal_Resize_Cursor,
      Vertical_Resize_Cursor, Diagonal_Resize_Cursor, Hand_Cursor);
   for Cursor_Style use
     (Default_Cursor => 0, Text_Cursor => 1, Horizontal_Resize_Cursor => 2,
      Vertical_Resize_Cursor => 3, Diagonal_Resize_Cursor => 4,
      Hand_Cursor => 5);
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
      Fullscreenable, Pointer_Capture, Fixed_Size, Graceful_Close,
      Capture_Protected);
   for Window_Feature use
     (Decorated => 1, Resizable => 2, Minimizable => 4, Maximizable => 8,
      Closeable => 16, Fullscreenable => 32, Pointer_Capture => 64,
      Fixed_Size => 128, Graceful_Close => 256, Capture_Protected => 512);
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

   ---------------------------------------------------------------------------
   --  Generalized compositor layer stack (Phase 2: Configure_Layer /
   --  Set_Input_Regions). Privileged roles (Bottom, App_Overlay, Input_Method,
   --  Assistive_Overlay) are admission-only on the compositor side.
   ---------------------------------------------------------------------------
   type Layer_Role is
     (Layer_Window, Layer_Bottom, Layer_Shell, Layer_App_Overlay,
      Layer_Shell_Popup, Layer_Input_Method, Layer_Assistive_Overlay);
   for Layer_Role use
     (Layer_Window => 0, Layer_Bottom => 1, Layer_Shell => 2,
      Layer_App_Overlay => 3, Layer_Shell_Popup => 4,
      Layer_Input_Method => 5, Layer_Assistive_Overlay => 6);

   type Layer_Anchor is
     (Anchor_Free, Anchor_Top_Left, Anchor_Top, Anchor_Top_Right,
      Anchor_Left, Anchor_Center, Anchor_Right,
      Anchor_Bottom_Left, Anchor_Bottom, Anchor_Bottom_Right,
      Anchor_Attach_Window);
   for Layer_Anchor use
     (Anchor_Free => 0, Anchor_Top_Left => 1, Anchor_Top => 2,
      Anchor_Top_Right => 3, Anchor_Left => 4, Anchor_Center => 5,
      Anchor_Right => 6, Anchor_Bottom_Left => 7, Anchor_Bottom => 8,
      Anchor_Bottom_Right => 9, Anchor_Attach_Window => 10);

   type Layer_Exclusive_Edge is
     (Edge_None, Edge_Top, Edge_Bottom, Edge_Left, Edge_Right);
   for Layer_Exclusive_Edge use
     (Edge_None => 0, Edge_Top => 1, Edge_Bottom => 2,
      Edge_Left => 3, Edge_Right => 4);

   type Layer_Input_Mode is
     (Input_Interactive, Input_Pass_Through, Input_Regions);
   for Layer_Input_Mode use
     (Input_Interactive => 0, Input_Pass_Through => 1, Input_Regions => 2);

   type Layer_Focus_Policy is
     (Focus_Normal, Focus_Never, Focus_On_Demand);
   for Layer_Focus_Policy use
     (Focus_Normal => 0, Focus_Never => 1, Focus_On_Demand => 2);

   type Layer_Alpha_Mode is (Alpha_Opaque, Alpha_Straight);
   for Layer_Alpha_Mode use (Alpha_Opaque => 0, Alpha_Straight => 1);

   subtype Layer_Margin is Natural range 0 .. 4_096;
   subtype Layer_Exclusive_Thickness is Natural range 0 .. 1_024;

   type Layer_Config_Request is record
      Surface             : Live_Surface_Name := 1;
      Role                : Layer_Role := Layer_Window;
      Anchor              : Layer_Anchor := Anchor_Free;
      Exclusive_Edge      : Layer_Exclusive_Edge := Edge_None;
      Exclusive_Thickness : Layer_Exclusive_Thickness := 0;
      Input_Mode          : Layer_Input_Mode := Input_Interactive;
      Focus_Policy        : Layer_Focus_Policy := Focus_Normal;
      Alpha_Mode          : Layer_Alpha_Mode := Alpha_Opaque;
      Margin_Left         : Layer_Margin := 0;
      Margin_Top          : Layer_Margin := 0;
      Margin_Right        : Layer_Margin := 0;
      Margin_Bottom       : Layer_Margin := 0;
      Attach_Surface      : Surface_Name := 0;
   end record;

   function Valid_Layer_Config (Item : Layer_Config_Request) return Boolean is
     ((if Item.Exclusive_Edge /= Edge_None then Item.Exclusive_Thickness > 0
       else Item.Exclusive_Thickness = 0)
      and then (if Item.Anchor = Anchor_Attach_Window
                then Item.Attach_Surface /= 0
                else Item.Attach_Surface = 0));

   type Layer_Config_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Layer_Config_Request;
         when False => null;
      end case;
   end record;

   function Decode_Layer_Config (Wire : Wire_Message) return Layer_Config_Decoding
     with Post =>
       (if Decode_Layer_Config'Result.Valid then
          Valid_Layer_Config (Decode_Layer_Config'Result.Value));
   function Encode_Layer_Config (Item : Layer_Config_Request) return Wire_Message
     with Pre => Valid_Layer_Config (Item);

   type Layer_Config_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success =>
            Area   : Rectangle;
            Serial : Unsigned_64;
         when others => null;
      end case;
   end record;

   function Decode_Layer_Config_Result (Wire : Wire_Message) return Layer_Config_Result;
   function Encode_Layer_Config_Result (Item : Layer_Config_Result) return Wire_Message;

   subtype Input_Region_Index is Natural range 0 .. 7;
   subtype Input_Region_Count is Natural range 0 .. 8;

   type Input_Region_Request is record
      Surface : Live_Surface_Name := 1;
      Index   : Input_Region_Index := 0;
      Count   : Input_Region_Count := 0;
      Area    : Rectangle := (0, 0, 0, 0);
   end record;

   function Valid_Input_Region (Item : Input_Region_Request) return Boolean is
     (if Item.Count = 0 then
        Item.Index = 0 and then Item.Area = (0, 0, 0, 0)
      else
        Item.Index < Item.Count);

   type Input_Region_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Input_Region_Request;
         when False => null;
      end case;
   end record;

   function Decode_Input_Region (Wire : Wire_Message) return Input_Region_Decoding
     with Post =>
       (if Decode_Input_Region'Result.Valid then
          Valid_Input_Region (Decode_Input_Region'Result.Value));
   function Encode_Input_Region (Item : Input_Region_Request) return Wire_Message
     with Pre => Valid_Input_Region (Item);

   ---------------------------------------------------------------------------
   --  Secure Input-Method (OSK / Emoji / IME) protocol (Phase 3/4).
   --  Inject_Input_Method and Query_Input_Method are strictly gated to the
   --  single admitted Input_Method_Layer provider; Super is never injectable.
   ---------------------------------------------------------------------------
   type Input_Method_Hint is
     (IME_Hint_None, IME_Hint_Plain_Text, IME_Hint_Password, IME_Hint_Numeric,
      IME_Hint_Search, IME_Hint_URL, IME_Hint_Email, IME_Hint_Multiline,
      IME_Hint_Emoji);
   for Input_Method_Hint use
     (IME_Hint_None => 0, IME_Hint_Plain_Text => 1, IME_Hint_Password => 2,
      IME_Hint_Numeric => 3, IME_Hint_Search => 4, IME_Hint_URL => 5,
      IME_Hint_Email => 6, IME_Hint_Multiline => 7, IME_Hint_Emoji => 8);

   type Text_Input_Report_Request is record
      Surface : Live_Surface_Name := 1;
      Hint    : Input_Method_Hint := IME_Hint_None;
      Caret   : Rectangle := (0, 0, 0, 0);
   end record;

   type Text_Input_Report_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : Text_Input_Report_Request;
         when False => null;
      end case;
   end record;

   function Decode_Text_Input_Report (Wire : Wire_Message) return Text_Input_Report_Decoding;
   function Encode_Text_Input_Report (Item : Text_Input_Report_Request) return Wire_Message;

   type IME_Action_Kind is (IME_Commit_Text, IME_Commit_Key);
   for IME_Action_Kind use (IME_Commit_Text => 1, IME_Commit_Key => 2);

   function Valid_IME_Codepoint (CP : Unsigned_32) return Boolean is
     (CP >= 16#0020#
      and then CP <= 16#10FFFF#
      and then CP /= 16#007F#
      and then CP not in 16#D800# .. 16#DFFF#);

   type IME_Inject_Request is record
      Surface   : Live_Surface_Name := 1;
      Action    : IME_Action_Kind := IME_Commit_Text;
      Codepoint : Unsigned_32 := 16#0020#;
      Key       : HID_Usage := No_HID_Usage;
      Modifiers : Modifier_Payload := (others => <>);
   end record;

   function Valid_IME_Inject (Item : IME_Inject_Request) return Boolean is
     (case Item.Action is
         when IME_Commit_Text =>
           Valid_IME_Codepoint (Item.Codepoint)
           and then Item.Key = No_HID_Usage,
         when IME_Commit_Key =>
           Valid_HID_Usage (Item.Key)
           and then not Item.Modifiers.Super
           and then not Item.Modifiers.Repeat
           and then Item.Modifiers.Reserved_Mods = 0
           and then Item.Modifiers.Reserved_High = 0);

   type IME_Inject_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True => Value : IME_Inject_Request;
         when False => null;
      end case;
   end record;

   function Decode_IME_Inject (Wire : Wire_Message) return IME_Inject_Decoding
     with Post =>
       (if Decode_IME_Inject'Result.Valid then
          Valid_IME_Inject (Decode_IME_Inject'Result.Value));
   function Encode_IME_Inject (Item : IME_Inject_Request) return Wire_Message
     with Pre => Valid_IME_Inject (Item);

   type IME_Query_Result (Status : Status_Code := Invalid_Request) is record
      case Status is
         when Success =>
            Active : Boolean := False;
            Hint   : Input_Method_Hint := IME_Hint_None;
            Caret  : Rectangle := (0, 0, 0, 0);
         when others => null;
      end case;
   end record;

   function Decode_IME_Query (Wire : Wire_Message) return Destroy_Decoding;
   function Encode_IME_Query (Surface : Live_Surface_Name) return Wire_Message;
   function Decode_IME_Query_Result (Wire : Wire_Message) return IME_Query_Result;
   function Encode_IME_Query_Result (Item : IME_Query_Result) return Wire_Message;

   --  Application -> Deskbar toast/notification posting (single atomic IPC call,
   --  up to 29 bytes split between Title [1..14] and Detail [0..15]).
   type Notification_Urgency is (Notify_Low, Notify_Normal, Notify_Critical);
   for Notification_Urgency use (Notify_Low => 0, Notify_Normal => 1, Notify_Critical => 2);
   subtype Notification_Title_Len is Natural range 1 .. 14;
   subtype Notification_Detail_Len is Natural range 0 .. 15;
   type Notification_Request is record
      Level      : Notification_Urgency := Notify_Normal;
      Title_Len  : Notification_Title_Len := 1;
      Detail_Len : Notification_Detail_Len := 0;
      Text       : String (1 .. 29) := [others => ' '];
   end record;
   type Notification_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True  => Value : Notification_Request;
         when False => null;
      end case;
   end record;
   function Make_Notification
     (Title  : String;
      Detail : String := "";
      Level  : Notification_Urgency := Notify_Normal) return Notification_Request;
   function Encode_Notification (Item : Notification_Request) return Wire_Message;
   function Decode_Notification (Wire : Wire_Message) return Notification_Decoding;

   ---------------------------------------------------------------------------
   --  Application -> Deskbar live CVIF status widget (Set_Deskbar_Widget /
   --  Clear_Deskbar_Widget). One atomic 4-word IPC call carries a stock CVIF
   --  icon name (1..12 ASCII chars), optional 1..4 char ribbon, optional 1..8
   --  char side reading, and optional 24-bit RGB status dot. Desktop owns
   --  rendering via CuBit.UI.Icon_Catalogs/Icon_Ribbons/Icon_Badges and
   --  automatically reaps widgets when the owning process exits.
   ---------------------------------------------------------------------------
   subtype Deskbar_Widget_Slot is Natural range 0 .. 5;
   Deskbar_Widget_Clear_All : constant Natural := 255;
   subtype Deskbar_Icon_Len    is Natural range 0 .. 12;
   subtype Deskbar_Ribbon_Len  is Natural range 0 .. 4;
   subtype Deskbar_Reading_Len is Natural range 0 .. 8;

   type Deskbar_Widget_Request is record
      Slot        : Deskbar_Widget_Slot := 0;
      Icon        : String (1 .. 12)    := [others => ASCII.NUL];
      Icon_Len    : Deskbar_Icon_Len    := 0;
      Ribbon      : String (1 .. 4)     := [others => ASCII.NUL];
      Ribbon_Len  : Deskbar_Ribbon_Len  := 0;
      Reading     : String (1 .. 8)     := [others => ASCII.NUL];
      Reading_Len : Deskbar_Reading_Len := 0;
      Has_Dot     : Boolean             := False;
      Dot_Fill    : RGB24               := 0;
   end record;

   function Valid_Deskbar_Widget (Item : Deskbar_Widget_Request) return Boolean is
     (Item.Icon_Len in 1 .. 12
      and then (for all I in 1 .. Item.Icon_Len =>
                  Character'Pos (Item.Icon (I)) in 33 .. 126)
      and then (for all I in 1 .. Item.Ribbon_Len =>
                  Character'Pos (Item.Ribbon (I)) in 32 .. 126)
      and then (for all I in 1 .. Item.Reading_Len =>
                  Character'Pos (Item.Reading (I)) in 32 .. 126));

   type Deskbar_Widget_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True  => Value : Deskbar_Widget_Request;
         when False => null;
      end case;
   end record;

   type Deskbar_Clear_Request is record
      Clear_All : Boolean             := False;
      Slot      : Deskbar_Widget_Slot := 0;
   end record;

   type Deskbar_Clear_Decoding (Valid : Boolean := False) is record
      case Valid is
         when True  => Value : Deskbar_Clear_Request;
         when False => null;
      end case;
   end record;

   function Make_Deskbar_Widget
     (Slot     : Deskbar_Widget_Slot;
      Icon     : String;
      Reading  : String := "";
      Ribbon   : String := "";
      Has_Dot  : Boolean := False;
      Dot_Fill : RGB24 := 0) return Deskbar_Widget_Request;
   function Encode_Deskbar_Widget (Item : Deskbar_Widget_Request) return Wire_Message
     with Pre => Valid_Deskbar_Widget (Item);
   function Decode_Deskbar_Widget (Wire : Wire_Message) return Deskbar_Widget_Decoding
     with Post =>
       (if Decode_Deskbar_Widget'Result.Valid then
          Valid_Deskbar_Widget (Decode_Deskbar_Widget'Result.Value));
   function Encode_Deskbar_Clear (Item : Deskbar_Clear_Request) return Wire_Message;
   function Decode_Deskbar_Clear (Wire : Wire_Message) return Deskbar_Clear_Decoding;
end CuBit.Desktop_Protocol;
