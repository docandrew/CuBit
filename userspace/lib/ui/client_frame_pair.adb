with CuBit.Desktop.Client;
with CuBit.Foundation.Contracts.Desktop;
with Client_Canvas_Geometry;
with UI_Desktop_Service;
package body Client_Frame_Pair is
   package Frames renames Client_Frame_Buffer;
   package DC     renames CuBit.Desktop.Client;
   package CD     renames CuBit.Foundation.Contracts.Desktop;
   use type DP.Status_Code, DP.Wire_Message, Pub.Configuration_Result;
   use type System.Address;
   use type DP.Live_Surface_Name;
   procedure Reset (O : in out Owner; Ready : out Boolean) is
   begin
      Ready := Allocated_Bytes (O) = 0 and then not O.Painting and then
        (O.Closing or O.Config.Status /= DP.Success);
      if Ready then
         O.Config := (Status => DP.Invalid_Request);
         O.Next := 1;
         O.Previous_Current := False;
         O.Closing := False;
      end if;
   end Reset;
   function Configuration (O : Owner) return Pub.Configuration_Result is (O.Config);
   function Allocated_Bytes (O : Owner) return Natural is
     (Frames.Capacity (O.Frames (1)) + Frames.Capacity (O.Frames (2)));
   function Pending (O : Owner) return Boolean is
     (O.Config.Status = DP.Success and then Debt.Nonempty (Debt.Publication_Damage (O.Damage)));
   function Address (O : Owner) return System.Address is
     (if O.Painting and not O.Closing then Frames.Writable_Address (O.Frames (O.Next))
      else System.Null_Address);
   function Previous_Address (O : Owner) return System.Address is
     (if O.Painting and not O.Closing and O.Previous_Current
      then Frames.Readable_Address (O.Frames (if O.Next = 1 then 2 else 1))
      else System.Null_Address);
   procedure Configure (O : in out Owner; Surface : DP.Live_Surface_Name; OK : out Boolean) is
      Result  : Pub.Configuration_Result;
      Wire    : DP.Wire_Message;
      Outcome : DC.Call_Outcome;
   begin
      OK := False;
      if O.Closing or else O.Painting or else
        (O.Config.Status = DP.Success and O.Surface /= Surface)
      then return; end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Pub_Configuration,
         Pub.Encode_Query ((Surface, 0), False), Wire, Outcome,
         Deadline_Ms => 2_000, Check_Status => False);
      if not DC.Succeeded (Outcome) then
         return;
      end if;
      Result := Pub.Decode_Configuration (Wire);
      if Result.Status /= DP.Success or else Wire /= Pub.Encode_Configuration (Result) then return; end if;
      if Result /= O.Config then
         O.Config := Result;
         O.Surface := Surface;
         O.Damage := Debt.Open ((0, 0, Natural (Result.Value.Width), Natural (Result.Value.Height)));
         O.Previous_Current := False;
      end if;
      OK := True;
   end Configure;
   --  No ring (Use_Ring False): the synchronous calls.
   No_Ring : Client_Surface_Ring.Connection;

   procedure Begin_Paint_With
     (O : in out Owner; Ring : in out Client_Surface_Ring.Connection; Use_Ring : Boolean;
      Changed : Debt.Box; Repair : out Debt.Box; Ready : out Boolean) is
      Bytes : Natural;
      Released : Boolean;
   begin
      Repair := Debt.Empty;
      Ready := False;
      if O.Closing or O.Painting or O.Config.Status /= DP.Success then return; end if;
      --  Every change is owed where it lies on the surface; the caller
      --  forgets its damage once this was reached (CuBit.UI.App).
      Debt.Note_Change (O.Damage, Changed);
      if not Pending (O) then return; end if;
      Bytes := Natural (DP.Byte_Length (O.Config.Value.Layout));
      if Frames.Capacity (O.Frames (O.Next)) /= 0 then
         if Use_Ring then
            Frames.Prepare_Write (O.Frames (O.Next), Ring, Ready);
         else
            Frames.Prepare_Write (O.Frames (O.Next), Ready);
         end if;
         if not Ready then
            --  If the other slot is free (e.g. its previous publication was
            --  refused after a resize), switch to it instead of waiting on the
            --  currently displayed slot that cannot retire until replaced.
            declare
               Other : constant Debt.Slot := (if O.Next = 1 then 2 else 1);
               Other_Ready : Boolean := False;
            begin
               if Frames.Capacity (O.Frames (Other)) = 0 then
                  O.Next := Other;
                  O.Previous_Current := False;
               elsif not Frames.Awaiting (O.Frames (Other)) then
                  if Use_Ring then
                     Frames.Prepare_Write (O.Frames (Other), Ring, Other_Ready);
                  else
                     Frames.Prepare_Write (O.Frames (Other), Other_Ready);
                  end if;
                  if Other_Ready then
                     O.Next := Other;
                     O.Previous_Current := False;
                     Ready := True;
                  end if;
               end if;
            end;
            if Frames.Capacity (O.Frames (O.Next)) /= 0 and then not Ready then
               return;
            end if;
         end if;
         -- Only the retired, writable candidate may change allocation size.
         -- The other buffer stays visible throughout resize.
         if Frames.Capacity (O.Frames (O.Next)) /= 0
           and then Frames.Capacity (O.Frames (O.Next)) /= ((Bytes - 1) / 4096 + 1) * 4096
         then
            Frames.Release (O.Frames (O.Next), Released);
            Ready := False;
            if not Released then return; end if;
         end if;
      end if;
      if Frames.Capacity (O.Frames (O.Next)) = 0 then
         Frames.Allocate (O.Frames (O.Next), Bytes, Ready);
         if not Ready then return; end if;
      end if;
      Ready := Frames.Writable_Address (O.Frames (O.Next)) /= System.Null_Address;
      if Ready then
         Repair := Debt.Required (O.Damage, O.Next);
         O.Painting := True;
      end if;
   end Begin_Paint_With;
   procedure Begin_Paint (O : in out Owner; Changed : Debt.Box;
                          Repair : out Debt.Box; Ready : out Boolean) is
   begin
      Begin_Paint_With (O, No_Ring, False, Changed, Repair, Ready);
   end Begin_Paint;
   procedure Begin_Paint (O : in out Owner; Ring : in out Client_Surface_Ring.Connection;
                          Changed : Debt.Box; Repair : out Debt.Box; Ready : out Boolean) is
   begin
      Begin_Paint_With (O, Ring, True, Changed, Repair, Ready);
   end Begin_Paint;
   procedure Cancel_Paint (O : in out Owner) is
   begin O.Painting := False; end Cancel_Paint;
   procedure Publish_With
     (O : in out Owner; Ring : in out Client_Surface_Ring.Connection; Use_Ring : Boolean;
      Rendered : Debt.Box; Accepted : out Boolean; Input_After : Interfaces.Unsigned_64) is
      package G renames Client_Canvas_Geometry;
      Changed : Debt.Box;
      Left, Top, Right, Bottom : Natural;
   begin
      Accepted := False;
      if not O.Painting or O.Closing or O.Config.Status /= DP.Success then return; end if;
      O.Painting := False;
      if not Debt.Nonempty (Rendered) or else
        not Debt.Contains (Debt.Bounds (O.Damage), Rendered) or else
        not Debt.Contains (Rendered, Debt.Required (O.Damage, O.Next))
      then return; end if;
      Changed := Debt.Publication_Damage (O.Damage);
      Left := G.Edge (Changed.Left, O.Config.Value.Numerator, O.Config.Value.Denominator);
      Top := G.Edge (Changed.Top, O.Config.Value.Numerator, O.Config.Value.Denominator);
      Right := G.Edge (Changed.Right, O.Config.Value.Numerator, O.Config.Value.Denominator);
      Bottom := G.Edge (Changed.Bottom, O.Config.Value.Numerator, O.Config.Value.Denominator);
      -- Zero physical extent can occur below unit density; publish full damage
      -- because the protocol's empty rectangle is its full-surface sentinel.
      if Use_Ring then
         Frames.Present (O.Frames (O.Next), Ring, O.Surface, O.Config.Value.Epoch,
           (DP.Pixel_Coordinate (Left), DP.Pixel_Coordinate (Top),
            DP.Pixel_Extent (Right - Left), DP.Pixel_Extent (Bottom - Top)), Accepted, Input_After);
      else
         Frames.Present (O.Frames (O.Next), O.Surface, O.Config.Value.Epoch,
           (DP.Pixel_Coordinate (Left), DP.Pixel_Coordinate (Top),
            DP.Pixel_Extent (Right - Left), DP.Pixel_Extent (Bottom - Top)), Accepted, Input_After);
      end if;
      if Accepted then
         Debt.Published (O.Damage, O.Next, Rendered);
         O.Next := (if O.Next = 1 then 2 else 1);
      end if;
      --  Accepted: the slot just painted becomes the other one. Not: this
      --  slot holds the newest pixels and will be painted again.
      O.Previous_Current := Accepted;
   end Publish_With;
   procedure Publish (O : in out Owner; Rendered : Debt.Box; Accepted : out Boolean;
                      Input_After : Interfaces.Unsigned_64 := 0) is
   begin
      Publish_With (O, No_Ring, False, Rendered, Accepted, Input_After);
   end Publish;
   procedure Publish (O : in out Owner; Ring : in out Client_Surface_Ring.Connection;
                      Rendered : Debt.Box; Accepted : out Boolean;
                      Input_After : Interfaces.Unsigned_64 := 0) is
   begin
      Publish_With (O, Ring, True, Rendered, Accepted, Input_After);
   end Publish;

   procedure Note_Answer
     (O : in out Owner; Ring : in out Client_Surface_Ring.Connection;
      Tag : Client_Surface_Ring.Token; Answer : Compositor_Surface_Wire.Result;
      Matched, Refused : out Boolean) is
   begin
      Refused := False;
      for I in O.Frames'Range loop
         Frames.Note_Answer (O.Frames (I), Ring, Tag, Answer, Matched, Refused);
         if Matched then
            if Refused then
               --  Slot I was refused by Desktop (e.g. stale epoch after a
               --  resize) while the other slot remains displayed and cannot
               --  retire until replaced. Reuse slot I next to avoid deadlock.
               if not O.Painting then
                  O.Next := I;
                  O.Previous_Current := False;
               end if;
               if O.Config.Status = DP.Success then
                  --  Not shown: everything is owed again.
                  Debt.Invalidate (O.Damage, Debt.Bounds (O.Damage));
               end if;
            end if;
            return;
         end if;
      end loop;
   end Note_Answer;

   function Awaiting (O : Owner) return Boolean is
     (Frames.Awaiting (O.Frames (O.Next)));

   procedure Close (O : in out Owner; Released : out Boolean) is
      OK : Boolean;
   begin
      O.Closing := True;
      O.Painting := False;
      Released := True;
      for I in O.Frames'Range loop
         Frames.Release (O.Frames (I), OK);
         Released := Released and OK;
      end loop;
   end Close;
end Client_Frame_Pair;
