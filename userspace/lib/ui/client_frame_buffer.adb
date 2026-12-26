with Interfaces; use Interfaces;
with CuBit.Desktop.Client;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Handles.Memory_Objects;
with Memory_Object_ABI;
with CuBit.Log;
with UI_Desktop_Service;
package body Client_Frame_Buffer is
   package P   renames Client_Frame_State;
   package DC  renames CuBit.Desktop.Client;
   package CD  renames CuBit.Foundation.Contracts.Desktop;
   package F   renames CuBit.Foundation;
   package MO  renames CuBit.Handles.Memory_Objects;
   package MA  renames Memory_Object_ABI;
   use type MA.Outcome;
   use type P.Phase;
   use type DP.Status_Code;
   use type DP.Surface_Name;
   use type DP.Wire_Message;
   use type Pub.Receipt;

   Call_Timeout_Ms : constant F.Milliseconds := 2_000;
   Next_Buffer_Id : Pub.Identity := 1;

   function Call (Op : CD.Op_Kind; Request : DP.Wire_Message) return DP.Wire_Message is
      Wire    : DP.Wire_Message;
      Outcome : DC.Call_Outcome;
   begin
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, Op, Request, Wire, Outcome,
         Deadline_Ms => Call_Timeout_Ms, Check_Status => False);
      if not DC.Succeeded (Outcome) then
         return (others => <>);
      end if;
      return Wire;
   end Call;

   function Call_Lending
     (Op : CD.Op_Kind; Request : DP.Wire_Message; Loan : CuBit.Memory_Loans.Buffer)
      return DP.Wire_Message
   is
      Wire    : DP.Wire_Message;
      Outcome : DC.Call_Outcome;
   begin
      DC.Call_Wire_With_Loan
        (UI_Desktop_Service.Endpoint, Op, Request, Loan, Wire, Outcome,
         Deadline_Ms  => Call_Timeout_Ms,
         Check_Status => False,
         Revoke_After => False,
         Wipe_After   => False);
      if not DC.Succeeded (Outcome) then
         return (others => <>);
      end if;
      return Wire;
   end Call_Lending;

   procedure Receipt
     (Op : CD.Op_Kind; Request : DP.Wire_Message; Label : Pub.Receipt_Label;
      Result : out Pub.Receipt; Canonical : out Boolean)
   is
      Wire : constant DP.Wire_Message := Call (Op, Request);
   begin
      Result := Pub.Decode_Receipt (Wire, Label);
      Canonical := Wire = Pub.Encode_Receipt (Result, Label);
   end Receipt;

   procedure Receipt_Lending
     (Op : CD.Op_Kind; Request : DP.Wire_Message; Loan : CuBit.Memory_Loans.Buffer;
      Label : Pub.Receipt_Label; Result : out Pub.Receipt; Canonical : out Boolean)
   is
      Wire : constant DP.Wire_Message := Call_Lending (Op, Request, Loan);
   begin
      Result := Pub.Decode_Receipt (Wire, Label);
      Canonical := Wire = Pub.Encode_Receipt (Result, Label);
   end Receipt_Lending;

   function Writable_Address (B : Buffer) return System.Address is
     (if B.Policy.Mode = P.Writable and then CuBit.Memory_Loans.Ready (B.Loan)
      then B.Loan.Base else System.Null_Address);
   function Readable_Address (B : Buffer) return System.Address is
     (if B.Bytes > 0 and then CuBit.Memory_Loans.Ready (B.Loan)
      then B.Loan.Base else System.Null_Address);
   function Capacity (B : Buffer) return Natural is (B.Bytes);

   procedure Allocate (B : in out Buffer; Bytes : Natural; OK : out Boolean) is
      Pages : Unsigned_64;
   begin
      OK := False;
      if B.Policy.Mode /= P.Empty or else Bytes = 0 then
         return;
      end if;
      Pages := Unsigned_64 ((Bytes - 1) / 4096 + 1);
      CuBit.Memory_Loans.Create_Mapped (Pages, B.Loan, OK);
      if not OK then return; end if;
      B.Bytes := Natural (Pages) * 4096;
      B.Buffer_Id := Next_Buffer_Id;
      if Next_Buffer_Id < Pub.Identity'Last then
         Next_Buffer_Id := Next_Buffer_Id + 1;
      end if;
      B.Registered_Surface := 0;
      P.Allocate (B.Policy);
   end Allocate;

   procedure Prepare_Write (B : in out Buffer; Ready : out Boolean) is
      Result : Pub.Receipt;
      Canonical : Boolean;
   begin
      Ready := False;
      if B.Policy.Mode = P.Held then
         Receipt (CD.Op_Pub_Retirement,
                  Pub.Encode_Query ((B.Surface, Unsigned_64 (B.Policy.Ticket)), True),
                  Pub.Retirement_Label, Result, Canonical);
         if not Canonical then P.Quarantine (B.Policy); return; end if;
         if Result.Status = DP.Bad_State then return; end if;
         if Result.Status /= DP.Success or else Result.Epoch /= Unsigned_64 (B.Policy.Epoch) or else
           Result.Ticket /= Unsigned_64 (B.Policy.Ticket)
         then P.Quarantine (B.Policy); return; end if;
         P.Retire (B.Policy, P.Identity (Result.Epoch), P.Identity (Result.Ticket), True);
      end if;
      if B.Policy.Mode = P.Sealed then
         P.Reopen (B.Policy, True);
      end if;
      Ready := B.Policy.Mode = P.Writable;
   end Prepare_Write;

   procedure Present
     (B : in out Buffer; Surface : DP.Live_Surface_Name; Epoch : Pub.Identity;
      Area : DP.Rectangle; Accepted : out Boolean;
      Input_After : Interfaces.Unsigned_64 := 0)
   is
      Canonical : Boolean;
      Staged, Published : Pub.Receipt;
   begin
      Accepted := False;
      if B.Policy.Mode /= P.Writable or else not DP.Valid_Damage (Area) then return; end if;
      P.Seal (B.Policy, True);
      Receipt_Lending (CD.Op_Pub_Stage,
                       Pub.Encode_Stage ((Surface, Epoch, B.Buffer_Id)), B.Loan,
                       Pub.Stage_Label, Staged, Canonical);
      if not Canonical then P.Quarantine (B.Policy); return; end if;
      if Staged.Status /= DP.Success then return; end if;
      if Staged.Epoch /= Epoch then P.Quarantine (B.Policy); return; end if;
      B.Surface := Surface;
      B.Registered_Surface := Surface;
      P.Borrow (B.Policy, P.Identity (Staged.Epoch), P.Identity (Staged.Ticket));
      Receipt (CD.Op_Pub_Publish,
               Pub.Encode_Publish ((Surface, Epoch, Staged.Ticket, Area, Input_After)),
               Pub.Publish_Label, Published, Canonical);
      if not Canonical then P.Quarantine (B.Policy); return; end if;
      if Published.Status = DP.Success and then Published /= Staged then
         P.Quarantine (B.Policy); return;
      end if;
      Accepted := Published = Staged;
   end Present;

   ---------------------------------------------------------------------------
   --  The surface ring path.
   ---------------------------------------------------------------------------
   package Wire renames Compositor_Surface_Wire;
   use type Wire.Request_Kind;
   use type Client_Surface_Ring.Submit_Result;
   use type Client_Surface_Ring.Token;

   function Awaiting (B : Buffer) return Boolean is (B.Publish_Tag /= 0 or else B.Await_Tag /= 0);

   --  Ask once for B's retirement (answered when Desktop no longer reads it).
   procedure Request_Retirement (B : in out Buffer; Ring : in out Client_Surface_Ring.Connection) is
      Result : Client_Surface_Ring.Submit_Result;
   begin
      if B.Policy.Mode /= P.Held or else B.Await_Tag /= 0 then
         return;
      end if;
      Client_Surface_Ring.Submit
        (Ring, (Kind => Wire.Await_Retirement, Surface => B.Surface,
                Retiring_Epoch => Pub.Identity (B.Policy.Epoch), Ticket => Pub.Identity (B.Policy.Ticket)),
         B.Await_Tag, Result);
      if Result /= Client_Surface_Ring.Queued then
         B.Await_Tag := 0;
      end if;
   end Request_Retirement;

   procedure Prepare_Write
     (B : in out Buffer; Ring : in out Client_Surface_Ring.Connection; Ready : out Boolean) is
   begin
      Ready := False;
      if B.Policy.Mode = P.Held then
         Request_Retirement (B, Ring);
         return;
      end if;
      if B.Policy.Mode = P.Sealed and then B.Publish_Tag = 0 then
         P.Reopen (B.Policy, True);
      end if;
      Ready := B.Policy.Mode = P.Writable;
   end Prepare_Write;

   procedure Present
     (B : in out Buffer; Ring : in out Client_Surface_Ring.Connection;
      Surface : DP.Live_Surface_Name; Epoch : Pub.Identity;
      Area : DP.Rectangle; Accepted : out Boolean;
      Input_After : Interfaces.Unsigned_64 := 0)
   is
      Result : Client_Surface_Ring.Submit_Result;
   begin
      Accepted := False;
      if B.Policy.Mode /= P.Writable or else not DP.Valid_Damage (Area) or else Awaiting (B) then
         return;
      end if;
      --  First frame of a newly allocated buffer on this surface: hand Desktop
      --  the CAP_MEMORY handle once via Stage_Label + Publish_Label; when this
      --  frame retires Desktop parks the mapping by Buffer_Id, and every
      --  subsequent frame runs zero-syscall through the surface ring.
      if B.Registered_Surface /= Surface then
         Present (B, Surface, Epoch, Area, Accepted, Input_After);
         if Accepted or else B.Policy.Mode = P.Held then
            Request_Retirement (B, Ring);
         end if;
         return;
      end if;
      if not Client_Surface_Ring.Can_Submit (Ring, Wire.Publish) then
         return;
      end if;
      P.Seal (B.Policy, True);
      Client_Surface_Ring.Submit
        (Ring, (Kind => Wire.Publish, Surface => Surface, Area => Area, Input_After => Input_After,
                Epoch => Epoch, Buffer_Id => B.Buffer_Id),
         B.Publish_Tag, Result);
      if Result /= Client_Surface_Ring.Queued then
         B.Publish_Tag := 0;
         P.Reopen (B.Policy, True);
         return;
      end if;
      B.Surface := Surface;
      B.Publish_Epoch := Epoch;
      Accepted := True;
   end Present;

   procedure Note_Answer
     (B : in out Buffer; Ring : in out Client_Surface_Ring.Connection;
      Tag : Client_Surface_Ring.Token; Answer : Compositor_Surface_Wire.Result;
      Matched, Refused : out Boolean) is
   begin
      Matched := False;
      Refused := False;
      if Tag = 0 then
         return;
      end if;
      if Tag = B.Publish_Tag and then Answer.Kind = Wire.Publish then
         Matched := True;
         B.Publish_Tag := 0;
         if Answer.Status = DP.Success and then Answer.Epoch = B.Publish_Epoch
           and then B.Policy.Mode = P.Sealed
         then
            P.Borrow (B.Policy, P.Identity (Answer.Epoch), P.Identity (Answer.Ticket));
            Request_Retirement (B, Ring);
         elsif Answer.Status = DP.Success then
            CuBit.Log.Warning
              ("ui-frames: quarantined on Publish epoch/mode mismatch (got="
               & Unsigned_64'Image (Answer.Epoch)
               & " want=" & Unsigned_64'Image (B.Publish_Epoch) & ")");
            P.Quarantine (B.Policy);
         else
            B.Registered_Surface := 0;
            Refused := True;
         end if;
      elsif Tag = B.Await_Tag and then Answer.Kind = Wire.Await_Retirement then
         Matched := True;
         B.Await_Tag := 0;
         if Answer.Status = DP.Success then
            if B.Policy.Mode = P.Held and then Natural (Answer.Epoch) = B.Policy.Epoch
              and then Natural (Answer.Ticket) = B.Policy.Ticket
            then
               P.Retire (B.Policy, P.Identity (Answer.Epoch), P.Identity (Answer.Ticket), True);
            else
               CuBit.Log.Warning ("ui-frames: quarantined on Await_Retirement mismatch");
               P.Quarantine (B.Policy);
            end if;
         elsif Answer.Status in DP.Bad_Object | DP.Denied | DP.Invalid_Request then
            CuBit.Log.Warning
              ("ui-frames: quarantined on Await_Retirement status="
               & DP.Status_Code'Image (Answer.Status));
            P.Quarantine (B.Policy);
         end if;
      end if;
   end Note_Answer;

   procedure Release (B : in out Buffer; Released : out Boolean) is
      Retired : Boolean := True;
      Desc : MO.Description;
   begin
      Released := B.Policy.Mode = P.Empty;
      if Released then return; end if;
      if CuBit.Memory_Loans.Ready (B.Loan) then
         if B.Policy.Mode = P.Writable then
            --  Retired or never-lent buffer: drop any parked Desktop mapping
            --  before checking whether any active reader still holds it.
            CuBit.Memory_Loans.Revoke_Peers (B.Loan);
         end if;
         if MO.Describe (B.Loan.Mem, MA.Counts_View, Desc) = MA.Done
           and then (Desc.Value and (2 ** MA.Half_Bits - 1)) > 1
         then
            Retired := False;
         end if;
      end if;
      if Retired then
         CuBit.Memory_Loans.Close (B.Loan);
         Released := True;
         P.Release (B.Policy, True, True);
      else
         Released := False;
         --  A Writable (already retired) buffer whose peer handle is still
         --  draining asynchronously in Desktop's loan retirement path must
         --  not be permanently quarantined into Uncertain: keep it Writable
         --  so resize retries Release cleanly on the next wakeup.
         if B.Policy.Mode /= P.Writable then
            P.Release (B.Policy, False, False);
         end if;
      end if;
      if Released then
         B.Bytes := 0;
         B.Registered_Surface := 0;
         B.Publish_Tag := 0; B.Await_Tag := 0;
      end if;
   end Release;
end Client_Frame_Buffer;
