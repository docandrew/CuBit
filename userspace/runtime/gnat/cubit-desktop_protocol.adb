pragma Ada_2022;
package body CuBit.Desktop_Protocol with SPARK_Mode is
   Word_Radix : constant Unsigned_64 := 2 ** 32;
   function Decode_Operation (Label : Unsigned_32) return Operation_Decoding is
   begin
      for Item in Operation loop
         if Label = Code (Item) then
            return (True, Item);
         end if;
      end loop;
      return (Valid => False);
   end Decode_Operation;

   function Header
     (Wire : Wire_Message; Kind : Operation; Length : Unsigned_8 := 4)
      return Boolean is
     (Wire.Label = Code (Kind) and Wire.Length = Length and Wire.Flags = 0
       and Wire.Reserved = 0)
     with Annotate => (GNATprove, Inline_For_Proof);

   function Encode_Taskbar (Item : Taskbar_Request) return Wire_Message is
      W : Payload := [others => 0];
   begin
      W (0) := Unsigned_64 (Item.Surface);
      for J in 0 .. 11 loop
         W (1 + J / 8) := W (1 + J / 8) or
           Shift_Left (Character'Pos (Item.Name (J + 1)), 8 * (J mod 8));
      end loop;
      W (2) := W (2) or Shift_Left (Unsigned_64 (Item.Value), 32);
      W (3) := Unsigned_64 (Item.Fill) or Shift_Left (Unsigned_64 (Item.Ink), 24)
        or Shift_Left (Taskbar_Kind'Pos (Item.Kind), 48)
        or Shift_Left (Unsigned_64 (Item.Anchor), 51)
        or Shift_Left (Unsigned_64 (Item.Limit), 54)
        or Shift_Left (Boolean'Pos (Item.Omit), 61);
      return (Label => Code (Set_Taskbar_Item), Length => 4, Words => W, others => <>);
   end Encode_Taskbar;

   function Decode_Taskbar (Wire : Wire_Message) return Taskbar_Decoding is
      W : Payload renames Wire.Words;
      Form : constant Natural := Natural (Shift_Right (W (3), 48) and 7);
      Anchor : constant Natural := Natural (Shift_Right (W (3), 51) and 7);
      Limit : constant Natural := Natural (Shift_Right (W (3), 54) and 127);
      N : constant Unsigned_64 := Shift_Right (W (2), 32);
      Item : Taskbar_Request;
   begin
      if not Header (Wire, Set_Taskbar_Item) or else W (0) = 0
        or else Shift_Right (W (3), 62) /= 0 or else N > Unsigned_64 (Natural'Last)
        or else Form > Taskbar_Kind'Pos (Taskbar_Kind'Last) or else Anchor > 4
        or else Limit not in 1 .. 99
      then
         return (Valid => False);
      end if;
      Item.Surface := Live_Surface_Name (W (0));
      for J in 0 .. 11 loop
         Item.Name (J + 1) := Character'Val (Shift_Right (W (1 + J / 8), 8 * (J mod 8)) and 255);
         if Item.Name (J + 1) /= ASCII.NUL then
            Item.Length := J + 1;
         end if;
      end loop;
      Item.Kind := Taskbar_Kind'Val (Form);
      Item.Anchor := Anchor;
      Item.Limit := Limit;
      Item.Omit := (W (3) and 2 ** 61) /= 0;
      Item.Fill := RGB24 (W (3) and 16#FF_FFFF#);
      Item.Ink := RGB24 (Shift_Right (W (3), 24) and 16#FF_FFFF#);
      Item.Value := Natural (N);
      return (if Valid_Taskbar (Item) then (True, Item) else (Valid => False));
   end Decode_Taskbar;

   function Decode_Status (Wire : Wire_Message; Expected : Operation)
      return Status_Code is
   begin
      if not Header (Wire, Expected, 1) or else Wire.Words (1) /= 0 or else
        Wire.Words (2) /= 0 or else Wire.Words (3) /= 0
      then
         return Invalid_Request;
      end if;
      for Status in Status_Code loop
         if Wire.Words (0) = Status_Code'Enum_Rep (Status) then
            return Status;
         end if;
      end loop;
      return Invalid_Request;
   end Decode_Status;

   function Encode_Status (Kind : Operation; Status : Status_Code)
      return Wire_Message is
     (Code (Kind), 1, 0, 0, [Status_Code'Enum_Rep (Status), 0, 0, 0]);

   function Decode_Destroy (Wire : Wire_Message) return Destroy_Decoding is
     (if not Header (Wire, Destroy_Surface) or else Wire.Words (0) = 0 or else
       Wire.Words (1) /= 0 or else Wire.Words (2) /= 0 or else
       Wire.Words (3) /= 0
      then (Valid => False)
      else (True, (Surface => Live_Surface_Name (Wire.Words (0)))));

   function Encode_Destroy (Item : Destroy_Request) return Wire_Message is
     (Code (Destroy_Surface), 4, 0, 0, [Unsigned_64 (Item.Surface), 0, 0, 0]);

   function Decode_Cursor (Wire : Wire_Message) return Cursor_Decoding is
   begin
      if not Header (Wire, Set_Pointer_Cursor) or else
        Wire.Words (0) = 0 or else Wire.Words (2) /= 0 or else
        Wire.Words (3) /= 0
      then
         return (Valid => False);
      end if;
      for Style in Cursor_Style loop
         if Wire.Words (1) = Cursor_Style'Enum_Rep (Style) then
            return (True, (Live_Surface_Name (Wire.Words (0)), Style));
         end if;
      end loop;
      return (Valid => False);
   end Decode_Cursor;

   function Encode_Cursor (Item : Cursor_Request) return Wire_Message is
     (Code (Set_Pointer_Cursor), 4, 0, 0,
      [Unsigned_64 (Item.Surface), Cursor_Style'Enum_Rep (Item.Style), 0, 0]);

   function Make_Title (Text : String) return Inline_Title is
      Size : constant Title_Length :=
        Natural'Min (Text'Length, Title_Length'Last);
      Result : Inline_Title (Size) := (Size, [others => Character'Val (0)]);
   begin
      for Index in Result.Text'Range loop
         Result.Text (Index) := Text (Text'First + (Index - 1));
      end loop;
      return Result;
   end Make_Title;

   function Decode_Title_Kind
     (Wire : Wire_Message; Kind : Operation) return Title_Decoding;
   function Decode_Title_Kind
     (Wire : Wire_Message; Kind : Operation) return Title_Decoding
   is
      Size : constant Unsigned_64 := Shift_Right (Wire.Words (3), 56);
   begin
      if not Header (Wire, Kind) or else
        Wire.Words (0) = 0 or else Size > Unsigned_64 (Title_Length'Last)
      then
         return (Valid => False);
      end if;
      declare
         Title : Inline_Title (Title_Length (Size)) :=
           (Title_Length (Size), [others => Character'Val (0)]);
         Byte : Unsigned_64;
      begin
         for Index in 1 .. Title_Length'Last loop
            Byte := Shift_Right (Wire.Words (1 + (Index - 1) / 8),
                                 ((Index - 1) mod 8) * 8) and 255;
            if Index <= Title.Length then
               Title.Text (Index) := Character'Val (Byte);
            elsif Byte /= 0 then
               --  No hidden payload after the declared title.
               return (Valid => False);
            end if;
         end loop;
         return (True, (Live_Surface_Name (Wire.Words (0)), Title));
      end;
   end Decode_Title_Kind;

   function Encode_Title_Kind
     (Item : Title_Request; Kind : Operation) return Wire_Message;
   function Encode_Title_Kind
     (Item : Title_Request; Kind : Operation) return Wire_Message
   is
      Wire : Wire_Message :=
        (Code (Kind), 4, 0, 0,
         [Unsigned_64 (Item.Surface), 0, 0,
          Shift_Left (Unsigned_64 (Item.Title.Length), 56)]);
   begin
      for Index in Item.Title.Text'Range loop
         Wire.Words (1 + (Index - 1) / 8) :=
           Wire.Words (1 + (Index - 1) / 8) or
             Shift_Left (Unsigned_64 (Character'Pos (Item.Title.Text (Index))),
                         ((Index - 1) mod 8) * 8);
      end loop;
      return Wire;
   end Encode_Title_Kind;

   function Decode_Title (Wire : Wire_Message) return Title_Decoding is
     (Decode_Title_Kind (Wire, Set_Window_Title));

   function Encode_Title (Item : Title_Request) return Wire_Message is
     (Encode_Title_Kind (Item, Set_Window_Title));

   function Decode_Title_Append (Wire : Wire_Message) return Title_Decoding is
     (Decode_Title_Kind (Wire, Append_Window_Title));

   function Encode_Title_Append (Item : Title_Request) return Wire_Message is
     (Encode_Title_Kind (Item, Append_Window_Title));

   function Decode_Create (Wire : Wire_Message) return Create_Decoding is
     (if not Header (Wire, Create_Surface) or else Wire.Words (3) > 1 or else
        Wire.Words (0) > Unsigned_64 (Pixel_Extent'Last) or else
        Wire.Words (1) > Unsigned_64 (Pixel_Extent'Last) or else
        Wire.Words (2) > 2
      then (Valid => False)
      else
        (True, (Pixel_Extent (Wire.Words (0)), Pixel_Extent (Wire.Words (1)),
                (case Wire.Words (2) is
                   when 0 => Plain_Surface,
                   when 1 => Shell_Surface,
                   when others => Window_Surface),
                (if Wire.Words (3) = 0 then Desktop_Sized else Preferred_Size))));

   --  Surface_Kind's representation (the Enum_Rep), spelled out so the
   --  round trip with Decode_Create's case is immediate for the provers.
   function Kind_Word (Kind : Surface_Kind) return Unsigned_64 is
     (case Kind is
        when Plain_Surface => 0,
        when Shell_Surface => 1,
        when Window_Surface => 2)
     with Annotate => (GNATprove, Inline_For_Proof);

   --  Window_Sizing's representation, likewise spelled out.
   function Sizing_Word (Sizing : Window_Sizing) return Unsigned_64 is
     (case Sizing is
        when Desktop_Sized => 0,
        when Preferred_Size => 1)
     with Annotate => (GNATprove, Inline_For_Proof);

   function Encode_Create (Item : Create_Request) return Wire_Message is
     (Label => Code (Create_Surface), Length => 4,
      Words => [Unsigned_64 (Item.Width), Unsigned_64 (Item.Height),
                Kind_Word (Item.Kind), Sizing_Word (Item.Sizing)], others => <>);

   function Decode_Creation_Result
     (Wire : Wire_Message) return Creation_Result is
     (if Header (Wire, Create_Surface, 2) and then Wire.Words (0) = 0 and then
        Wire.Words (2) = 0 and then Wire.Words (3) = 0
      then
         (case Wire.Words (1) is
            when 1 => (Status => Denied),
            when 2 => (Status => Bad_Object),
            when 3 => (Status => Bad_State),
            when 5 => (Status => Unsupported),
            when 6 => (Status => Resources_Exhausted),
            when others => (Status => Invalid_Request))
      elsif Header (Wire, Create_Surface) and then Wire.Words (0) /= 0 and then
        Wire.Words (1) in 1 .. Unsigned_64 (Pixel_Extent'Last) and then
        Wire.Words (2) in 1 .. Unsigned_64 (Pixel_Extent'Last) and then
          Wire.Words (3) /= 0
      then
         (Success, Live_Surface_Name (Wire.Words (0)),
          Positive_Extent (Wire.Words (1)),
          Positive_Extent (Wire.Words (2)), Wire.Words (3))
      else (Status => Invalid_Request));

   function Encode_Creation_Result
     (Item : Creation_Result) return Wire_Message is
   begin
      if Item.Status = Success then
         return (Label => Code (Create_Surface), Length => 4,
                 Words => [Unsigned_64 (Item.Surface),
                           Unsigned_64 (Item.Width),
                           Unsigned_64 (Item.Height), Item.Serial],
                 others => <>);
      else
         return (Label => Code (Create_Surface), Length => 2,
                 Words => [0, Status_Code'Enum_Rep (Item.Status), 0, 0],
                 others => <>);
      end if;
   end Encode_Creation_Result;

   subtype Failure_Status is Status_Code range Denied .. Resources_Exhausted;
   function Failure (Wire : Wire_Message; Kind : Operation)
      return Failure_Status;
   function Failure (Wire : Wire_Message; Kind : Operation)
      return Failure_Status is
   begin
      if not Header (Wire, Kind, 1) or else Wire.Words (1) /= 0 or else
        Wire.Words (2) /= 0 or else Wire.Words (3) /= 0
      then
         return Invalid_Request;
      end if;
      case Wire.Words (0) is
         when 1 => return Denied;
         when 2 => return Bad_Object;
         when 3 => return Bad_State;
         when 5 => return Unsupported;
         when 6 => return Resources_Exhausted;
         when others => return Invalid_Request;
      end case;
   end Failure;

   function Revision_Word (Revision : Protocol_Revision) return Unsigned_64 is
     (Unsigned_64 (Revision.Major) +
      Unsigned_64 (Revision.Minor) * Word_Radix);

   function Decode_Hello (Wire : Wire_Message) return Hello_Decoding is
     (if not Header (Wire, Hello) or else Wire.Words (1) /= 0 or else
       Wire.Words (2) /= 0 or else Wire.Words (3) /= 0
      then (Valid => False)
      else (True, (Unsigned_32 (Wire.Words (0) mod Word_Radix),
                   Unsigned_32 (Wire.Words (0) / Word_Radix))));

   function Encode_Hello (Revision : Protocol_Revision) return Wire_Message is
     (Code (Hello), 4, 0, 0, [Revision_Word (Revision), 0, 0, 0]);

   function Valid_Empty_Request
     (Wire : Wire_Message; Kind : Empty_Session_Operation) return Boolean is
     (Header (Wire, Kind) and then Wire.Words = [0, 0, 0, 0]);

   function Encode_Empty_Request (Kind : Empty_Session_Operation)
      return Wire_Message is
     (Code (Kind), 4, 0, 0, [others => 0]);

   function Session_Failure (Wire : Wire_Message; Kind : Operation)
      return Failure_Status is
     (if Header (Wire, Kind, 2) and then Wire.Words (0) = 0 and then
       Wire.Words (2) = 0 and then Wire.Words (3) = 0
      then Failure ((Code (Kind), 1, 0, 0, [Wire.Words (1), 0, 0, 0]), Kind)
      else Invalid_Request);

   function Decode_Hello_Result (Wire : Wire_Message) return Hello_Result is
     (if Header (Wire, Hello) and then Wire.Words (0) /= 0 and then
       Wire.Words (1) = 0 and then
       Wire.Words (2) in 1 .. Unsigned_64 (Surface_Capacity'Last) and then
       Wire.Words (3) = Revision_Word (Current_Revision)
      then (Success, Session_Identifier (Wire.Words (0)),
            Surface_Capacity (Wire.Words (2)))
      else (Status => Session_Failure (Wire, Hello)));

   function Encode_Hello_Result (Item : Hello_Result) return Wire_Message is
     (if Item.Status = Success then
        (Code (Hello), 4, 0, 0,
         [Unsigned_64 (Item.Session), 0, Unsigned_64 (Item.Capacity),
          Revision_Word (Current_Revision)])
      else (Code (Hello), 2, 0, 0,
            [0, Status_Code'Enum_Rep (Item.Status), 0, 0]));

   function Decode_Information_Result (Wire : Wire_Message)
      return Information_Result is
     (if Header (Wire, Get_Information) and then
       Wire.Words (0) in 1 .. Unsigned_64 (Positive_Extent'Last) and then
       Wire.Words (1) in 1 .. Unsigned_64 (Positive_Extent'Last) and then
       Wire.Words (2) = Pixel_Format'Enum_Rep (BGRA_8888) and then
       Wire.Words (3) in 1 .. Unsigned_64 (Display_Scale'Last)
      then (Success, Positive_Extent (Wire.Words (0)),
            Positive_Extent (Wire.Words (1)), BGRA_8888,
            Display_Scale (Wire.Words (3)))
      else (Status => Session_Failure (Wire, Get_Information)));

   function Encode_Information_Result (Item : Information_Result)
      return Wire_Message is
     (if Item.Status = Success then
        (Code (Get_Information), 4, 0, 0,
         [Unsigned_64 (Item.Width), Unsigned_64 (Item.Height),
          Pixel_Format'Enum_Rep (Item.Format), Unsigned_64 (Item.Scale)])
      else (Code (Get_Information), 2, 0, 0,
            [0, Status_Code'Enum_Rep (Item.Status), 0, 0]));

   function Decode_Input_Request (Wire : Wire_Message)
      return Input_Request_Decoding is
   begin
      if Wire.Words (0) = 0 or else Wire.Words (3) /= 0 then
         return (Valid => False);
      elsif Header (Wire, Poll_Input) and then Wire.Words (2) = 0 then
         return (True, (Poll_Input, Live_Surface_Name (Wire.Words (0)),
                        Wire.Words (1)));
      elsif Header (Wire, Wait_Input) then
         return (True, (Wait_Input, Live_Surface_Name (Wire.Words (0)),
                        Wire.Words (1), Wire.Words (2)));
      else
         return (Valid => False);
      end if;
   end Decode_Input_Request;

   function Encode_Input_Request (Item : Input_Request) return Wire_Message is
     (Code (Item.Kind), 4, 0, 0,
      [Unsigned_64 (Item.Surface), Item.After_Serial,
       (if Item.Kind = Wait_Input then Item.Deadline else 0), 0]);

   function Decode_Input_Result
     (Wire : Wire_Message; Expected : Input_Operation) return Input_Result
   is
      Item : Input_Envelope;
   begin
      if Wire.Label /= Code (Expected) or else Wire.Length /= 4 or else
        Wire.Flags > More_Pending_Flag or else Wire.Reserved /= 0
      then
         return (Status => Failure (Wire, Expected));
      end if;
      for Kind in Input_Event_Kind loop
         if Wire.Words (0) = Input_Event_Kind'Enum_Rep (Kind) then
            Item := (Kind, Wire.Words (1), Wire.Words (2), Wire.Words (3),
                     Wire.Flags = More_Pending_Flag);
            if Valid_Input_Envelope (Item) then
               return (Success, Item);
            end if;
            return (Status => Invalid_Request);
         end if;
      end loop;
      return (Status => Invalid_Request);
   end Decode_Input_Result;

   function Encode_Input_Reply (Kind : Input_Operation; Item : Input_Envelope)
      return Wire_Message is
     (Code (Kind), 4, (if Item.More_Pending then More_Pending_Flag else 0), 0,
      [Input_Event_Kind'Enum_Rep (Item.Kind), Item.Serial,
       Item.Payload0, Item.Payload1]);

   function Decode_Resize (Wire : Wire_Message) return Resize_Decoding is
     (if not Header (Wire, Resize_Surface) or else Wire.Words (0) = 0 or else
       Wire.Words (1) > Unsigned_64 (Pixel_Extent'Last) or else
       Wire.Words (2) > Unsigned_64 (Pixel_Extent'Last) or else
       Wire.Words (3) /= 0
      then (Valid => False)
      else (True, (Live_Surface_Name (Wire.Words (0)),
                    Pixel_Extent (Wire.Words (1)),
                    Pixel_Extent (Wire.Words (2)))));

   function Encode_Resize (Item : Resize_Request) return Wire_Message is
     (Code (Resize_Surface), 4, 0, 0,
      [Unsigned_64 (Item.Surface), Unsigned_64 (Item.Width),
       Unsigned_64 (Item.Height), 0]);

   function Decode_Resize_Result (Wire : Wire_Message) return Resize_Result is
     (if Header (Wire, Resize_Surface) and then Wire.Words (0) = 0 and then
       Wire.Words (1) <= Unsigned_64 (Pixel_Extent'Last) and then
       Wire.Words (2) <= Unsigned_64 (Pixel_Extent'Last)
      then (Success, Pixel_Extent (Wire.Words (1)),
            Pixel_Extent (Wire.Words (2)), Wire.Words (3))
      else (Status => Failure (Wire, Resize_Surface)));

   function Encode_Resize_Result (Item : Resize_Result) return Wire_Message is
     (if Item.Status = Success then
        (Code (Resize_Surface), 4, 0, 0,
         [0, Unsigned_64 (Item.Width), Unsigned_64 (Item.Height), Item.Serial])
      else (Code (Resize_Surface), 1, 0, 0,
            [Status_Code'Enum_Rep (Item.Status), 0, 0, 0]));

   function Feature_Bits (Features : Window_Features) return Unsigned_64 is
      Result : Unsigned_64 := 0;
   begin
      for Feature in Window_Feature loop
         if Features (Feature) then
            Result := Result or Window_Feature'Enum_Rep (Feature);
         end if;
      end loop;
      return Result;
   end Feature_Bits;

   function Bounds_Fit (Minimum, Maximum : Unsigned_64) return Boolean is
     (Minimum mod Word_Radix <= Unsigned_64 (Pixel_Extent'Last) and
      Minimum / Word_Radix <= Unsigned_64 (Pixel_Extent'Last) and
      Maximum mod Word_Radix <= Unsigned_64 (Pixel_Extent'Last) and
      Maximum / Word_Radix <= Unsigned_64 (Pixel_Extent'Last));

   function Unpack_Bounds (Minimum, Maximum : Unsigned_64)
      return Window_Bounds
   is
     (Pixel_Extent (Minimum mod Word_Radix),
      Pixel_Extent (Minimum / Word_Radix),
      Pixel_Extent (Maximum mod Word_Radix),
      Pixel_Extent (Maximum / Word_Radix))
     with Pre => Bounds_Fit (Minimum, Maximum);

   function Decode_Limits (Wire : Wire_Message) return Limits_Decoding is
      Item : Limits_Request;
   begin
      if not Header (Wire, Set_Window_Limits) or else
        Wire.Words (0) = 0 or else
        not Bounds_Fit (Wire.Words (1), Wire.Words (2)) or else
        Wire.Words (3) > Feature_Bits ([others => True])
      then
         return (Valid => False);
      end if;
      Item.Surface := Live_Surface_Name (Wire.Words (0));
      Item.Bounds := Unpack_Bounds (Wire.Words (1), Wire.Words (2));
      if not Valid_Bounds (Item.Bounds) then
         return (Valid => False);
      end if;
      for Feature in Window_Feature loop
         Item.Features (Feature) :=
           (Wire.Words (3) and Window_Feature'Enum_Rep (Feature)) /= 0;
      end loop;
      return (True, Item);
   end Decode_Limits;

   function Encode_Limits (Item : Limits_Request) return Wire_Message is
     (Code (Set_Window_Limits), 4, 0, 0,
      [Unsigned_64 (Item.Surface),
       Unsigned_64 (Item.Bounds.Minimum_Width) +
         Unsigned_64 (Item.Bounds.Minimum_Height) * Word_Radix,
       Unsigned_64 (Item.Bounds.Maximum_Width) +
         Unsigned_64 (Item.Bounds.Maximum_Height) * Word_Radix,
       Feature_Bits (Item.Features)]);

   function Decode_Limits_Result (Wire : Wire_Message) return Limits_Result is
      Bounds : Window_Bounds;
   begin
      if not Header (Wire, Set_Window_Limits) or else
        Wire.Words (0) /= 0 or else
        not Bounds_Fit (Wire.Words (1), Wire.Words (2))
      then
         return (Status => Failure (Wire, Set_Window_Limits));
      end if;
      Bounds := Unpack_Bounds (Wire.Words (1), Wire.Words (2));
      if not Valid_Bounds (Bounds) then
         return (Status => Invalid_Request);
      end if;
      return (Success, Bounds, Wire.Words (3));
   end Decode_Limits_Result;

   function Encode_Limits_Result (Item : Limits_Result) return Wire_Message is
   begin
      if Item.Status = Success then
         return (Code (Set_Window_Limits), 4, 0, 0,
           [0, Unsigned_64 (Item.Bounds.Minimum_Width) +
                Unsigned_64 (Item.Bounds.Minimum_Height) * Word_Radix,
            Unsigned_64 (Item.Bounds.Maximum_Width) +
                Unsigned_64 (Item.Bounds.Maximum_Height) * Word_Radix,
            Item.Serial]);
      else
         return (Code (Set_Window_Limits), 1, 0, 0,
           [Status_Code'Enum_Rep (Item.Status), 0, 0, 0]);
      end if;
   end Encode_Limits_Result;

   function Decode_Present (Wire : Wire_Message) return Present_Decoding is
     (declare
      X : constant Unsigned_64 := Wire.Words (1) mod Word_Radix;
      Y : constant Unsigned_64 := Wire.Words (1) / Word_Radix;
      W : constant Unsigned_64 := Wire.Words (2) mod Word_Radix;
      H : constant Unsigned_64 := Wire.Words (2) / Word_Radix;
   begin
     (if not Header (Wire, Present_Surface) or else Wire.Words (0) = 0 or else
        Wire.Words (3) /= 0 or else
        X > Unsigned_64 (Pixel_Coordinate'Last) or else
        Y > Unsigned_64 (Pixel_Coordinate'Last) or else
        W > Unsigned_64 (Pixel_Extent'Last) or else
        H > Unsigned_64 (Pixel_Extent'Last) or else
        not ((W > 0 and H > 0) or else (W = 0 and H = 0 and X = 0 and Y = 0))
      then (Valid => False)
      else (True, (Live_Surface_Name (Wire.Words (0)),
                   (Pixel_Coordinate (X), Pixel_Coordinate (Y),
                    Pixel_Extent (W), Pixel_Extent (H))))));

   function Encode_Present (Item : Present_Request) return Wire_Message is
     (Label => Code (Present_Surface), Length => 4,
      Words => [Unsigned_64 (Item.Surface),
                Unsigned_64 (Item.Area.X) + Unsigned_64 (Item.Area.Y) *
                  Word_Radix,
                Unsigned_64 (Item.Area.Width) +
                  Unsigned_64 (Item.Area.Height) * Word_Radix, 0],
      others => <>);

   function Decode_Attachment (Wire : Wire_Message)
      return Attachment_Decoding
   is
      Width : constant Unsigned_64 := Wire.Words (3) mod 2 ** 16;
      Height : constant Unsigned_64 :=
        (Wire.Words (3) / 2 ** 16) mod 2 ** 16;
      Pitch : constant Unsigned_64 := Wire.Words (3) / Word_Radix;
      Layout : Buffer_Layout;
   begin
      if not Header (Wire, Attach_Buffer) or else Wire.Words (0) = 0 or else
        Wire.Words (1) = 0 or else Wire.Words (2) /= 0 or else
        Width = 0 or else Height = 0 or else Pitch > Unsigned_64 (Buffer_Pitch'Last)
      then
         return (Valid => False);
      end if;
      Layout := (Positive_Extent (Width), Positive_Extent (Height),
                 Buffer_Pitch (Pitch));
      if not Valid_Layout (Layout) then
         return (Valid => False);
      end if;
      return (True, (Live_Surface_Name (Wire.Words (0)),
                     Wire.Words (1), Layout));
   end Decode_Attachment;

   function Encode_Attachment (Item : Attachment_Request) return Wire_Message
   is
     (Label => Code (Attach_Buffer), Length => 4,
      Words => [Unsigned_64 (Item.Surface), Item.Buffer_Id, 0,
                Unsigned_64 (Item.Layout.Width) +
                  Unsigned_64 (Item.Layout.Height) * 2 ** 16 +
                  Unsigned_64 (Item.Layout.Pitch) * Word_Radix], others => <>);

   function Clip
     (Area : Rectangle; Width, Height : Natural) return Rectangle is
      X : constant Natural := Natural'Min (Natural (Area.X), Width);
      Y : constant Natural := Natural'Min (Natural (Area.Y), Height);
   begin
      return (Pixel_Coordinate (X), Pixel_Coordinate (Y),
              Pixel_Extent (Natural'Min (Natural (Area.Width), Width - X)),
              Pixel_Extent (Natural'Min (Natural (Area.Height), Height - Y)));
   end Clip;

   function Surface_Access (Exists : Boolean; Owner, Caller : Unsigned_64)
     return Status_Code is
   begin
      if not Exists then
         return Bad_Object;
      elsif Caller = 0 or else Owner /= Caller then
         return Denied;
      else
         return Success;
      end if;
   end Surface_Access;

   function Decode_Layer_Config (Wire : Wire_Message) return Layer_Config_Decoding is
      Flags : constant Unsigned_64 := Wire.Words (1);
      Role_Code   : constant Unsigned_64 := Flags and 16#F#;
      Anchor_Code : constant Unsigned_64 := Shift_Right (Flags, 4) and 16#F#;
      Edge_Code   : constant Unsigned_64 := Shift_Right (Flags, 8) and 16#7#;
      Input_Code  : constant Unsigned_64 := Shift_Right (Flags, 11) and 16#3#;
      Focus_Code  : constant Unsigned_64 := Shift_Right (Flags, 13) and 16#3#;
      Alpha_Code  : constant Unsigned_64 := Shift_Right (Flags, 15) and 16#1#;
      Thick_Code  : constant Unsigned_64 := Shift_Right (Flags, 16) and 16#FFFF#;
      Reserved    : constant Unsigned_64 := Shift_Right (Flags, 32);
      Margins_W   : constant Unsigned_64 := Wire.Words (2);
      ML          : constant Unsigned_64 := Margins_W and 16#FFFF#;
      MT          : constant Unsigned_64 := Shift_Right (Margins_W, 16) and 16#FFFF#;
      MR          : constant Unsigned_64 := Shift_Right (Margins_W, 32) and 16#FFFF#;
      MB          : constant Unsigned_64 := Shift_Right (Margins_W, 48) and 16#FFFF#;
      Role_Found, Anchor_Found, Edge_Found, Input_Found, Focus_Found, Alpha_Found : Boolean := False;
      Item : Layer_Config_Request;
   begin
      if not Header (Wire, Configure_Layer) or else Wire.Words (0) = 0 or else
        Reserved /= 0 or else
        Thick_Code > Unsigned_64 (Layer_Exclusive_Thickness'Last) or else
        ML > Unsigned_64 (Layer_Margin'Last) or else
        MT > Unsigned_64 (Layer_Margin'Last) or else
        MR > Unsigned_64 (Layer_Margin'Last) or else
        MB > Unsigned_64 (Layer_Margin'Last)
      then
         return (Valid => False);
      end if;
      for R in Layer_Role loop
         if Role_Code = Layer_Role'Enum_Rep (R) then
            Item.Role := R;
            Role_Found := True;
            exit;
         end if;
      end loop;
      for A in Layer_Anchor loop
         if Anchor_Code = Layer_Anchor'Enum_Rep (A) then
            Item.Anchor := A;
            Anchor_Found := True;
            exit;
         end if;
      end loop;
      for E in Layer_Exclusive_Edge loop
         if Edge_Code = Layer_Exclusive_Edge'Enum_Rep (E) then
            Item.Exclusive_Edge := E;
            Edge_Found := True;
            exit;
         end if;
      end loop;
      for I in Layer_Input_Mode loop
         if Input_Code = Layer_Input_Mode'Enum_Rep (I) then
            Item.Input_Mode := I;
            Input_Found := True;
            exit;
         end if;
      end loop;
      for F in Layer_Focus_Policy loop
         if Focus_Code = Layer_Focus_Policy'Enum_Rep (F) then
            Item.Focus_Policy := F;
            Focus_Found := True;
            exit;
         end if;
      end loop;
      for M in Layer_Alpha_Mode loop
         if Alpha_Code = Layer_Alpha_Mode'Enum_Rep (M) then
            Item.Alpha_Mode := M;
            Alpha_Found := True;
            exit;
         end if;
      end loop;
      if not (Role_Found and Anchor_Found and Edge_Found and Input_Found and Focus_Found and Alpha_Found) then
         return (Valid => False);
      end if;
      Item.Surface := Live_Surface_Name (Wire.Words (0));
      Item.Exclusive_Thickness := Layer_Exclusive_Thickness (Thick_Code);
      Item.Margin_Left := Layer_Margin (ML);
      Item.Margin_Top := Layer_Margin (MT);
      Item.Margin_Right := Layer_Margin (MR);
      Item.Margin_Bottom := Layer_Margin (MB);
      Item.Attach_Surface := Surface_Name (Wire.Words (3));
      if not Valid_Layer_Config (Item) then
         return (Valid => False);
      end if;
      return (True, Item);
   end Decode_Layer_Config;

   function Encode_Layer_Config (Item : Layer_Config_Request) return Wire_Message is
      Flags : constant Unsigned_64 :=
        Unsigned_64 (Layer_Role'Enum_Rep (Item.Role))
        or Shift_Left (Unsigned_64 (Layer_Anchor'Enum_Rep (Item.Anchor)), 4)
        or Shift_Left (Unsigned_64 (Layer_Exclusive_Edge'Enum_Rep (Item.Exclusive_Edge)), 8)
        or Shift_Left (Unsigned_64 (Layer_Input_Mode'Enum_Rep (Item.Input_Mode)), 11)
        or Shift_Left (Unsigned_64 (Layer_Focus_Policy'Enum_Rep (Item.Focus_Policy)), 13)
        or Shift_Left (Unsigned_64 (Layer_Alpha_Mode'Enum_Rep (Item.Alpha_Mode)), 15)
        or Shift_Left (Unsigned_64 (Item.Exclusive_Thickness), 16);
      Margins_W : constant Unsigned_64 :=
        Unsigned_64 (Item.Margin_Left)
        or Shift_Left (Unsigned_64 (Item.Margin_Top), 16)
        or Shift_Left (Unsigned_64 (Item.Margin_Right), 32)
        or Shift_Left (Unsigned_64 (Item.Margin_Bottom), 48);
   begin
      return
        (Label  => Code (Configure_Layer),
         Length => 4,
         Flags  => 0,
         Reserved => 0,
         Words  => [Unsigned_64 (Item.Surface), Flags, Margins_W, Unsigned_64 (Item.Attach_Surface)]);
   end Encode_Layer_Config;

   function Decode_Layer_Config_Result (Wire : Wire_Message) return Layer_Config_Result is
      X : constant Unsigned_64 := Wire.Words (1) mod Word_Radix;
      Y : constant Unsigned_64 := Wire.Words (1) / Word_Radix;
      W : constant Unsigned_64 := Wire.Words (2) mod Word_Radix;
      H : constant Unsigned_64 := Wire.Words (2) / Word_Radix;
   begin
      if not Header (Wire, Configure_Layer) or else Wire.Words (0) /= 0 or else
        X > Unsigned_64 (Pixel_Coordinate'Last) or else
        Y > Unsigned_64 (Pixel_Coordinate'Last) or else
        W > Unsigned_64 (Pixel_Extent'Last) or else
        H > Unsigned_64 (Pixel_Extent'Last)
      then
         return (Status => Failure (Wire, Configure_Layer));
      end if;
      return
        (Status => Success,
         Area   => (Pixel_Coordinate (X), Pixel_Coordinate (Y), Pixel_Extent (W), Pixel_Extent (H)),
         Serial => Wire.Words (3));
   end Decode_Layer_Config_Result;

   function Encode_Layer_Config_Result (Item : Layer_Config_Result) return Wire_Message is
   begin
      if Item.Status = Success then
         return
           (Label => Code (Configure_Layer), Length => 4, Flags => 0, Reserved => 0,
            Words =>
              [0,
               Unsigned_64 (Item.Area.X) + Unsigned_64 (Item.Area.Y) * Word_Radix,
               Unsigned_64 (Item.Area.Width) + Unsigned_64 (Item.Area.Height) * Word_Radix,
               Item.Serial]);
      else
         return Encode_Status (Configure_Layer, Item.Status);
      end if;
   end Encode_Layer_Config_Result;

   function Decode_Input_Region (Wire : Wire_Message) return Input_Region_Decoding is
      Idx : constant Unsigned_64 := Wire.Words (1) and 16#FF#;
      Cnt : constant Unsigned_64 := Shift_Right (Wire.Words (1), 8) and 16#FF#;
      Res : constant Unsigned_64 := Shift_Right (Wire.Words (1), 16);
      X   : constant Unsigned_64 := Wire.Words (2) and 16#FFFF#;
      Y   : constant Unsigned_64 := Shift_Right (Wire.Words (2), 16) and 16#FFFF#;
      W   : constant Unsigned_64 := Shift_Right (Wire.Words (2), 32) and 16#FFFF#;
      H   : constant Unsigned_64 := Shift_Right (Wire.Words (2), 48) and 16#FFFF#;
      Item : Input_Region_Request;
   begin
      if not Header (Wire, Set_Input_Regions) or else
        Wire.Words (0) = 0 or else Res /= 0 or else Wire.Words (3) /= 0 or else
        Idx > Unsigned_64 (Input_Region_Index'Last) or else
        Cnt > Unsigned_64 (Input_Region_Count'Last)
      then
         return (Valid => False);
      end if;
      Item :=
        (Surface => Live_Surface_Name (Wire.Words (0)),
         Index   => Input_Region_Index (Idx),
         Count   => Input_Region_Count (Cnt),
         Area    => (Pixel_Coordinate (X), Pixel_Coordinate (Y), Pixel_Extent (W), Pixel_Extent (H)));
      if not Valid_Input_Region (Item) then
         return (Valid => False);
      end if;
      return (True, Item);
   end Decode_Input_Region;

   function Encode_Input_Region (Item : Input_Region_Request) return Wire_Message is
      Meta : constant Unsigned_64 :=
        Unsigned_64 (Item.Index) or Shift_Left (Unsigned_64 (Item.Count), 8);
      Rect_W : constant Unsigned_64 :=
        Unsigned_64 (Item.Area.X)
        or Shift_Left (Unsigned_64 (Item.Area.Y), 16)
        or Shift_Left (Unsigned_64 (Item.Area.Width), 32)
        or Shift_Left (Unsigned_64 (Item.Area.Height), 48);
   begin
      return
        (Label => Code (Set_Input_Regions), Length => 4, Flags => 0, Reserved => 0,
         Words => [Unsigned_64 (Item.Surface), Meta, Rect_W, 0]);
   end Encode_Input_Region;

   function Decode_Text_Input_Report (Wire : Wire_Message) return Text_Input_Report_Decoding is
      Hint_Code : constant Unsigned_64 := Wire.Words (1);
      X         : constant Unsigned_64 := Wire.Words (2) and 16#FFFF#;
      Y         : constant Unsigned_64 := Shift_Right (Wire.Words (2), 16) and 16#FFFF#;
      W         : constant Unsigned_64 := Shift_Right (Wire.Words (2), 32) and 16#FFFF#;
      H         : constant Unsigned_64 := Shift_Right (Wire.Words (2), 48) and 16#FFFF#;
      Item      : Text_Input_Report_Request;
      Found     : Boolean := False;
   begin
      if not Header (Wire, Report_Text_Input) or else Wire.Words (0) = 0 or else Wire.Words (3) /= 0 then
         return (Valid => False);
      end if;
      for HK in Input_Method_Hint loop
         if Hint_Code = Input_Method_Hint'Enum_Rep (HK) then
            Item.Hint := HK;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         return (Valid => False);
      end if;
      Item.Surface := Live_Surface_Name (Wire.Words (0));
      Item.Caret := (Pixel_Coordinate (X), Pixel_Coordinate (Y), Pixel_Extent (W), Pixel_Extent (H));
      return (True, Item);
   end Decode_Text_Input_Report;

   function Encode_Text_Input_Report (Item : Text_Input_Report_Request) return Wire_Message is
      Rect_W : constant Unsigned_64 :=
        Unsigned_64 (Item.Caret.X)
        or Shift_Left (Unsigned_64 (Item.Caret.Y), 16)
        or Shift_Left (Unsigned_64 (Item.Caret.Width), 32)
        or Shift_Left (Unsigned_64 (Item.Caret.Height), 48);
   begin
      return
        (Label => Code (Report_Text_Input), Length => 4, Flags => 0, Reserved => 0,
         Words => [Unsigned_64 (Item.Surface),
                   Unsigned_64 (Input_Method_Hint'Enum_Rep (Item.Hint)),
                   Rect_W, 0]);
   end Encode_Text_Input_Report;

   function Decode_IME_Inject (Wire : Wire_Message) return IME_Inject_Decoding is
      Act_Code : constant Unsigned_64 := Wire.Words (1);
      Item     : IME_Inject_Request;
   begin
      if not Header (Wire, Inject_Input_Method) or else Wire.Words (0) = 0 then
         return (Valid => False);
      end if;
      Item.Surface := Live_Surface_Name (Wire.Words (0));
      if Act_Code = IME_Action_Kind'Enum_Rep (IME_Commit_Text) then
         if Wire.Words (2) > Unsigned_64 (Unsigned_32'Last) or else Wire.Words (3) /= 0 then
            return (Valid => False);
         end if;
         Item.Action := IME_Commit_Text;
         Item.Codepoint := Unsigned_32 (Wire.Words (2));
         Item.Key := No_HID_Usage;
         Item.Modifiers := (others => <>);
      elsif Act_Code = IME_Action_Kind'Enum_Rep (IME_Commit_Key) then
         declare
            KP : constant Key_Payload := Decode_Key_Payload (Wire.Words (2));
            MP : constant Modifier_Payload := Decode_Modifier_Payload (Wire.Words (3));
         begin
            if KP.Reserved /= 0 then
               return (Valid => False);
            end if;
            Item.Action := IME_Commit_Key;
            Item.Codepoint := 16#0020#;
            Item.Key := KP.Usage;
            Item.Modifiers := MP;
         end;
      else
         return (Valid => False);
      end if;
      if not Valid_IME_Inject (Item) then
         return (Valid => False);
      end if;
      return (True, Item);
   end Decode_IME_Inject;

   function Encode_IME_Inject (Item : IME_Inject_Request) return Wire_Message is
   begin
      case Item.Action is
         when IME_Commit_Text =>
            return
              (Label => Code (Inject_Input_Method), Length => 4, Flags => 0, Reserved => 0,
               Words => [Unsigned_64 (Item.Surface),
                         Unsigned_64 (IME_Action_Kind'Enum_Rep (IME_Commit_Text)),
                         Unsigned_64 (Item.Codepoint), 0]);
         when IME_Commit_Key =>
            return
              (Label => Code (Inject_Input_Method), Length => 4, Flags => 0, Reserved => 0,
               Words => [Unsigned_64 (Item.Surface),
                         Unsigned_64 (IME_Action_Kind'Enum_Rep (IME_Commit_Key)),
                         Encode_Key_Payload ((Usage => Item.Key, Reserved => 0)),
                         Encode_Modifier_Payload (Item.Modifiers)]);
      end case;
   end Encode_IME_Inject;

   function Decode_IME_Query (Wire : Wire_Message) return Destroy_Decoding is
     (if not Header (Wire, Query_Input_Method) or else Wire.Words (0) = 0 or else
        Wire.Words (1) /= 0 or else Wire.Words (2) /= 0 or else Wire.Words (3) /= 0
      then (Valid => False)
      else (True, (Surface => Live_Surface_Name (Wire.Words (0)))));

   function Encode_IME_Query (Surface : Live_Surface_Name) return Wire_Message is
     (Label => Code (Query_Input_Method), Length => 4, Flags => 0, Reserved => 0,
      Words => [Unsigned_64 (Surface), 0, 0, 0]);

   function Decode_IME_Query_Result (Wire : Wire_Message) return IME_Query_Result is
      Active_W : constant Unsigned_64 := Wire.Words (1) and 16#1#;
      Hint_W   : constant Unsigned_64 := Shift_Right (Wire.Words (1), 8) and 16#FF#;
      Res_W    : constant Unsigned_64 := Shift_Right (Wire.Words (1), 16);
      X        : constant Unsigned_64 := Wire.Words (2) and 16#FFFF#;
      Y        : constant Unsigned_64 := Shift_Right (Wire.Words (2), 16) and 16#FFFF#;
      W        : constant Unsigned_64 := Shift_Right (Wire.Words (2), 32) and 16#FFFF#;
      H        : constant Unsigned_64 := Shift_Right (Wire.Words (2), 48) and 16#FFFF#;
      Hint     : Input_Method_Hint := IME_Hint_None;
      Found    : Boolean := False;
   begin
      if not Header (Wire, Query_Input_Method) or else Wire.Words (0) /= 0 or else
        Res_W /= 0 or else Wire.Words (3) /= 0
      then
         return (Status => Failure (Wire, Query_Input_Method));
      end if;
      for HK in Input_Method_Hint loop
         if Hint_W = Input_Method_Hint'Enum_Rep (HK) then
            Hint := HK;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         return (Status => Invalid_Request);
      end if;
      return
        (Status => Success,
         Active => Active_W /= 0,
         Hint   => Hint,
         Caret  => (Pixel_Coordinate (X), Pixel_Coordinate (Y), Pixel_Extent (W), Pixel_Extent (H)));
   end Decode_IME_Query_Result;

   function Encode_IME_Query_Result (Item : IME_Query_Result) return Wire_Message is
   begin
      if Item.Status = Success then
         declare
            Meta : constant Unsigned_64 :=
              (if Item.Active then 1 else 0)
              or Shift_Left (Unsigned_64 (Input_Method_Hint'Enum_Rep (Item.Hint)), 8);
            Rect_W : constant Unsigned_64 :=
              Unsigned_64 (Item.Caret.X)
              or Shift_Left (Unsigned_64 (Item.Caret.Y), 16)
              or Shift_Left (Unsigned_64 (Item.Caret.Width), 32)
              or Shift_Left (Unsigned_64 (Item.Caret.Height), 48);
         begin
            return
              (Label => Code (Query_Input_Method), Length => 4, Flags => 0, Reserved => 0,
               Words => [0, Meta, Rect_W, 0]);
         end;
      else
         return Encode_Status (Query_Input_Method, Item.Status);
      end if;
   end Encode_IME_Query_Result;

   function Make_Notification
     (Title  : String;
      Detail : String := "";
      Level  : Notification_Urgency := Notify_Normal) return Notification_Request
   is
      R  : Notification_Request := (Level => Level, others => <>);
      TL : constant Natural := Natural'Min (Title'Length, Notification_Title_Len'Last);
      DL : constant Natural := Natural'Min (Detail'Length, Notification_Detail_Len'Last);
   begin
      if TL = 0 then
         R.Title_Len := 1;
         R.Text (1) := '!';
      else
         R.Title_Len := TL;
         for I in 1 .. TL loop
            R.Text (I) := Title (Title'First + I - 1);
         end loop;
      end if;
      R.Detail_Len := DL;
      for I in 1 .. DL loop
         R.Text (R.Title_Len + I) := Detail (Detail'First + I - 1);
      end loop;
      return R;
   end Make_Notification;

   function Encode_Notification (Item : Notification_Request) return Wire_Message is
      W     : Payload := [others => 0];
      Total : constant Natural := Item.Title_Len + Item.Detail_Len;
   begin
      W (0) := Notification_Urgency'Enum_Rep (Item.Level)
        or Shift_Left (Unsigned_64 (Item.Title_Len), 8)
        or Shift_Left (Unsigned_64 (Item.Detail_Len), 16);
      for I in 1 .. Total loop
         declare
            Byte_Idx : constant Natural := I + 2;
            Word_Idx : constant Natural := Byte_Idx / 8;
            Shift    : constant Natural := (Byte_Idx mod 8) * 8;
         begin
            W (Word_Idx) := W (Word_Idx) or Shift_Left (Unsigned_64 (Character'Pos (Item.Text (I))), Shift);
         end;
      end loop;
      return (Label => Code (Post_Notification), Length => 4, Flags => 0, Reserved => 0, Words => W);
   end Encode_Notification;

   function Decode_Notification (Wire : Wire_Message) return Notification_Decoding is
      U_Raw : Unsigned_64;
      T_Raw : Unsigned_64;
      D_Raw : Unsigned_64;
      R     : Notification_Request;
   begin
      if not Header (Wire, Post_Notification, 4) then
         return (Valid => False);
      end if;
      U_Raw := Wire.Words (0) and 16#FF#;
      T_Raw := Shift_Right (Wire.Words (0), 8) and 16#FF#;
      D_Raw := Shift_Right (Wire.Words (0), 16) and 16#FF#;
      if U_Raw > 2 or else T_Raw < 1 or else T_Raw > 14 or else D_Raw > 15 then
         return (Valid => False);
      end if;
      R.Level := (case U_Raw is
                     when 0 => Notify_Low,
                     when 1 => Notify_Normal,
                     when others => Notify_Critical);
      R.Title_Len := Notification_Title_Len (T_Raw);
      R.Detail_Len := Notification_Detail_Len (D_Raw);
      for I in 1 .. R.Title_Len + R.Detail_Len loop
         declare
            Byte_Idx : constant Natural := I + 2;
            Word_Idx : constant Natural := Byte_Idx / 8;
            Shift    : constant Natural := (Byte_Idx mod 8) * 8;
            B        : constant Unsigned_64 := Shift_Right (Wire.Words (Word_Idx), Shift) and 16#FF#;
         begin
            if B < 32 or else B > 126 then
               R.Text (I) := ' ';
            else
               R.Text (I) := Character'Val (Natural (B));
            end if;
         end;
      end loop;
      return (Valid => True, Value => R);
   end Decode_Notification;

   function Make_Deskbar_Widget
     (Slot     : Deskbar_Widget_Slot;
      Icon     : String;
      Reading  : String := "";
      Ribbon   : String := "";
      Has_Dot  : Boolean := False;
      Dot_Fill : RGB24 := 0) return Deskbar_Widget_Request
   is
      R : Deskbar_Widget_Request :=
        (Slot => Slot, Has_Dot => Has_Dot, Dot_Fill => Dot_Fill, others => <>);
   begin
      R.Icon_Len := Natural'Min (Icon'Length, 12);
      for I in 1 .. R.Icon_Len loop
         R.Icon (I) := Icon (Icon'First + I - 1);
      end loop;
      R.Ribbon_Len := Natural'Min (Ribbon'Length, 4);
      for I in 1 .. R.Ribbon_Len loop
         R.Ribbon (I) := Ribbon (Ribbon'First + I - 1);
      end loop;
      R.Reading_Len := Natural'Min (Reading'Length, 8);
      for I in 1 .. R.Reading_Len loop
         R.Reading (I) := Reading (Reading'First + I - 1);
      end loop;
      return R;
   end Make_Deskbar_Widget;

   function Encode_Deskbar_Widget (Item : Deskbar_Widget_Request) return Wire_Message is
      W : Payload := [others => 0];
   begin
      W (0) := Unsigned_64 (Item.Slot)
        or (if Item.Has_Dot then Shift_Left (Unsigned_64 (1), 8) else 0)
        or Shift_Left (Unsigned_64 (Item.Dot_Fill), 16)
        or Shift_Left (Unsigned_64 (Item.Icon_Len), 40)
        or Shift_Left (Unsigned_64 (Item.Ribbon_Len), 48)
        or Shift_Left (Unsigned_64 (Item.Reading_Len), 56);
      for I in 1 .. Item.Icon_Len loop
         if I <= 8 then
            W (1) := W (1) or Shift_Left (Unsigned_64 (Character'Pos (Item.Icon (I))), (I - 1) * 8);
         else
            W (2) := W (2) or Shift_Left (Unsigned_64 (Character'Pos (Item.Icon (I))), (I - 9) * 8);
         end if;
      end loop;
      for I in 1 .. Item.Ribbon_Len loop
         W (2) := W (2) or Shift_Left (Unsigned_64 (Character'Pos (Item.Ribbon (I))), (I + 3) * 8);
      end loop;
      for I in 1 .. Item.Reading_Len loop
         W (3) := W (3) or Shift_Left (Unsigned_64 (Character'Pos (Item.Reading (I))), (I - 1) * 8);
      end loop;
      return (Label => Code (Set_Deskbar_Widget), Length => 4, Flags => 0, Reserved => 0, Words => W);
   end Encode_Deskbar_Widget;

   function Decode_Deskbar_Widget (Wire : Wire_Message) return Deskbar_Widget_Decoding is
      W       : Payload renames Wire.Words;
      Slot_U  : constant Unsigned_64 := W (0) and 16#FF#;
      Flags_U : constant Unsigned_64 := Shift_Right (W (0), 8) and 16#FF#;
      Dot_U   : constant Unsigned_64 := Shift_Right (W (0), 16) and 16#FF_FFFF#;
      IL_U    : constant Unsigned_64 := Shift_Right (W (0), 40) and 16#FF#;
      RL_U    : constant Unsigned_64 := Shift_Right (W (0), 48) and 16#FF#;
      TL_U    : constant Unsigned_64 := Shift_Right (W (0), 56) and 16#FF#;
      R       : Deskbar_Widget_Request;
   begin
      if not Header (Wire, Set_Deskbar_Widget, 4)
        or else Slot_U > Unsigned_64 (Deskbar_Widget_Slot'Last)
        or else Flags_U > 1
        or else IL_U < 1 or else IL_U > 12
        or else RL_U > 4
        or else TL_U > 8
      then
         return (Valid => False);
      end if;
      R.Slot := Deskbar_Widget_Slot (Slot_U);
      R.Has_Dot := Flags_U = 1;
      R.Dot_Fill := RGB24 (Dot_U);
      R.Icon_Len := Deskbar_Icon_Len (IL_U);
      R.Ribbon_Len := Deskbar_Ribbon_Len (RL_U);
      R.Reading_Len := Deskbar_Reading_Len (TL_U);
      for I in 1 .. R.Icon_Len loop
         declare
            B : constant Unsigned_64 :=
              (if I <= 8 then Shift_Right (W (1), (I - 1) * 8) and 16#FF#
               else Shift_Right (W (2), (I - 9) * 8) and 16#FF#);
         begin
            if B not in 33 .. 126 then
               return (Valid => False);
            end if;
            R.Icon (I) := Character'Val (Natural (B));
         end;
      end loop;
      for I in 1 .. R.Ribbon_Len loop
         declare
            B : constant Unsigned_64 := Shift_Right (W (2), (I + 3) * 8) and 16#FF#;
         begin
            if B not in 32 .. 126 then
               return (Valid => False);
            end if;
            R.Ribbon (I) := Character'Val (Natural (B));
         end;
      end loop;
      for I in 1 .. R.Reading_Len loop
         declare
            B : constant Unsigned_64 := Shift_Right (W (3), (I - 1) * 8) and 16#FF#;
         begin
            if B not in 32 .. 126 then
               return (Valid => False);
            end if;
            R.Reading (I) := Character'Val (Natural (B));
         end;
      end loop;
      if not Valid_Deskbar_Widget (R) then
         return (Valid => False);
      end if;
      return (Valid => True, Value => R);
   end Decode_Deskbar_Widget;

   function Encode_Deskbar_Clear (Item : Deskbar_Clear_Request) return Wire_Message is
      W0 : constant Unsigned_64 :=
        (if Item.Clear_All then Unsigned_64 (Deskbar_Widget_Clear_All)
         else Unsigned_64 (Item.Slot));
   begin
      return (Label => Code (Clear_Deskbar_Widget), Length => 1,
              Flags => 0, Reserved => 0, Words => [W0, 0, 0, 0]);
   end Encode_Deskbar_Clear;

   function Decode_Deskbar_Clear (Wire : Wire_Message) return Deskbar_Clear_Decoding is
      W0 : constant Unsigned_64 := Wire.Words (0);
   begin
      if not Header (Wire, Clear_Deskbar_Widget, 1)
        or else Wire.Words (1) /= 0 or else Wire.Words (2) /= 0 or else Wire.Words (3) /= 0
      then
         return (Valid => False);
      end if;
      if W0 = Unsigned_64 (Deskbar_Widget_Clear_All) then
         return (Valid => True, Value => (Clear_All => True, Slot => 0));
      elsif W0 <= Unsigned_64 (Deskbar_Widget_Slot'Last) then
         return (Valid => True, Value => (Clear_All => False, Slot => Deskbar_Widget_Slot (W0)));
      else
         return (Valid => False);
      end if;
   end Decode_Deskbar_Clear;
end CuBit.Desktop_Protocol;
