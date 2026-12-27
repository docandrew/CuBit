with System;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Desktop_Messages;
with CuBit.Desktop_Protocol;
with Clipboard_Gestures;
with Clipboard_Chords;
with Clipboard_Domain_Policy;
with Compositor_Clipboard_Protocol;
with CuBit.Guest_Clipboard_Protocol;
with Desktop_Logs;
with Desktop_Trust_Domains;

package body Desktop_Clipboard with SPARK_Mode => Off is
   package CS  renames Clipboard_Store;
   package G   renames Clipboard_Gestures;
   package K   renames Clipboard_Chords;
   package CDP renames Clipboard_Domain_Policy;
   package DI  renames Domain_Identities;
   package DTD renames Desktop_Trust_Domains;
   use type K.Ticket;
   use type CDP.Paste_Outcome;
   use type DI.Domain_Identity;
   package P renames Compositor_Clipboard_Protocol;
   package GCP renames CuBit.Guest_Clipboard_Protocol;
   package DP renames CuBit.Desktop_Protocol;
   package MO renames CuBit.Handles.Memory_Objects;
   use type CS.Entry_Name, CS.Sensitivity, CS.Offer_Outcome,
     CS.Paste_Outcome, CS.Payload_Length, CS.Millisecond;
   use type P.Sensitivity;
   use type G.Gesture;
   use type DP.Status_Code;
   use type CuBit.Messages.Process_ID;
   use type System.Address;

   LF : constant Character := Character'Val (10);

   Tickets : G.State;
   Transfer : CDP.Transfer_Token := CDP.No_Transfer_Token;
   Strict_Mode : Boolean := False;
   --  Tracks the Entry_Name of the last host-pushed clipboard item so
   --  Bidirectional mode never echoes host text back to the host.
   Last_Host_Entry : CS.Entry_Name := CS.No_Entry;
   --  Content passes through here between the client's window and the
   --  store, and is zeroed after every request: no secret lingers.
   Staging : CS.Payload_Bytes := [others => 0];

   subtype Window_Bytes is CS.Payload_Bytes;

   function Handles (Label : Unsigned_32) return Boolean is
     (Label = P.Offer_Label or else Label = P.Paste_Label
      or else Label = GCP.Op_Host_Push_Text
      or else Label = GCP.Op_Host_Poll_Guest);

   procedure Note_Key
     (Surface : Unsigned_64; Key : CuBit.Keys.Key; Modifiers : Unsigned_64;
      Now : Unsigned_64)
   is
      Kind : constant K.Ticket :=
        K.Ticket_Of ((Modifiers => CuBit.Keys.Modifiers_Of (Modifiers),
                      Pressed   => Key));
   begin
      if Surface = 0 then
         return;
      end if;
      case Kind is
         when K.Copy_Ticket =>
            G.Issue (Tickets, G.Copy_Gesture, G.Surface_Name (Surface),
                     G.Millisecond (Now));
         when K.Paste_Ticket =>
            G.Issue (Tickets, G.Paste_Gesture, G.Surface_Name (Surface),
                     G.Millisecond (Now));
         when K.No_Ticket =>
            null;
      end case;
   end Note_Key;

   procedure Note_Activation (Surface : Unsigned_64; Now : Unsigned_64) is
   begin
      if Surface /= 0 then
         pragma Assert (K.Activation_Ticket = K.Copy_Ticket);
         G.Issue (Tickets, G.Copy_Gesture, G.Surface_Name (Surface),
                  G.Millisecond (Now));
      end if;
   end Note_Activation;

   procedure Revoke_Gestures is
   begin
      G.Revoke (Tickets);
      CDP.Revoke_Transfer_Token (Transfer);
   end Revoke_Gestures;

   function Kind_Text (Kind : CS.Sensitivity) return String is
     (if Kind = CS.Sensitive then "sensitive" else "ordinary");

   function To_Store (Kind : P.Sensitivity) return CS.Sensitivity is
     (if Kind = P.Sensitive then CS.Sensitive else CS.Ordinary);
   function To_Wire (Kind : CS.Sensitivity) return P.Sensitivity is
     (if Kind = CS.Sensitive then P.Sensitive else P.Ordinary);

   function Offer_Reply (Value : P.Offer_Receipt) return CuBit.Messages.Message is
     (CuBit.Desktop_Messages.From_Wire (P.Encode (Value)));
   function Paste_Reply (Value : P.Paste_Receipt) return CuBit.Messages.Message is
     (CuBit.Desktop_Messages.From_Wire (P.Encode (Value)));

   --  Failure replies with a status known only at run time.
   function Offer_Refused (Why : DP.Status_Code) return CuBit.Messages.Message is
      Value : P.Offer_Receipt (Why);
   begin
      return Offer_Reply (Value);
   end Offer_Refused;
   function Paste_Refused (Why : DP.Status_Code) return CuBit.Messages.Message is
      Value : P.Paste_Receipt (Why);
   begin
      return Paste_Reply (Value);
   end Paste_Refused;

   --  The request must name the focused surface and come from its owner,
   --  and the owner must hold a fresh chord of the right kind for it.
   function Authorized
     (From : CuBit.Messages.Process_ID; Surface : P.Surface_Name;
      Focus : Unsigned_64; Focus_Owner : CuBit.Messages.Process_ID;
      Kind : G.Gesture; Now : Unsigned_64; Why : out DP.Status_Code)
     return Boolean
   is
      Granted : Boolean;
   begin
      if From = CuBit.Messages.No_Process or else Focus = 0 or else
        Unsigned_64 (Surface) /= Focus or else From /= Focus_Owner
      then
         Why := DP.Denied;
         Desktop_Logs.Write ("desktop: clipboard " &
           (if Kind = G.Copy_Gesture then "offer" else "paste") &
           " denied reason=not-focused" & LF);
         return False;
      end if;
      G.Redeem (Tickets, Kind, G.Surface_Name (Surface), G.Millisecond (Now),
                Granted);
      if not Granted then
         Why := DP.Denied;
         Desktop_Logs.Write ("desktop: clipboard " &
           (if Kind = G.Copy_Gesture then "offer" else "paste") &
           " denied reason=no-gesture" & LF);
         return False;
      end if;
      Why := DP.Success;
      return True;
   end Authorized;

   function Handle_Offer
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Focus : Unsigned_64; Focus_Owner : CuBit.Messages.Process_ID;
      Now : Unsigned_64) return CuBit.Messages.Message
   is
      Decoded : constant P.Offer_Decoding :=
        P.Decode_Offer (CuBit.Desktop_Messages.To_Wire (Request));
      Why : DP.Status_Code;
      Buf_Mem : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
      Name : CS.Entry_Name;
      Outcome : CS.Offer_Outcome;
      Shape : CS.Layout;
      Count : CS.Payload_Length;
   begin
      if not Decoded.Accepted then
         return Offer_Reply ((Status => DP.Invalid_Request));
      end if;
      if Request.senderDomain = DI.No_Domain then
         Desktop_Logs.Write ("desktop: clipboard offer denied reason=no-domain" & LF);
         return Offer_Refused (DP.Denied);
      end if;
      if DTD.Is_Locked then
         Desktop_Logs.Write ("desktop: clipboard offer denied reason=seat-locked" & LF);
         return Offer_Refused (DP.Denied);
      end if;
      if DTD.Is_Frozen (Request.senderDomain) then
         Desktop_Logs.Write ("desktop: clipboard offer denied reason=domain-frozen" & LF);
         return Offer_Refused (DP.Denied);
      end if;
      if not Authorized (From, Decoded.Value.Surface, Focus, Focus_Owner,
                         G.Copy_Gesture, Now, Why)
      then
         return Offer_Refused (Why);
      end if;
      Shape := (Type_Length => CS.Type_Name_Length (Decoded.Value.Shape.Type_Length),
                Text_Length => CS.Payload_Length (Decoded.Value.Shape.Text_Length),
                CCL_Length  => CS.Payload_Length (Decoded.Value.Shape.CCL_Length));
      Count := Shape.Type_Length + Shape.Text_Length + Shape.CCL_Length;
      CuBit.Memory_Loans.Map_Offered
        (From => From, Min_Bytes => Unsigned_64 (Count), Writable => False,
         Mem => Buf_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired or else Mapped = System.Null_Address then
         Desktop_Logs.Write ("desktop: clipboard offer denied reason=window" & LF);
         return Offer_Reply ((Status => DP.Denied));
      end if;
      declare
         Window : Window_Bytes
           with Import, Volatile, Address => Mapped;
      begin
         --  Copy, then validate and use only the copy (data-plane rule 1):
         --  the client can still write its window.
         for I in 1 .. Count loop
            Staging (I) := Window (I);
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Buf_Mem);
      CS.Offer (History, CS.Source_Identity (CuBit.Messages.To_Word (From)),
                CS.Millisecond (Now), To_Store (Decoded.Value.Kind), Shape,
                Staging, Name, Outcome,
                Owner_Domain => DI.To_Word (Request.senderDomain),
                Owner_Rank   => Unsigned_8 (DTD.Rank_Of (Request.senderDomain)));
      Staging := [others => 0];
      case Outcome is
         when CS.Stored =>
            if Decoded.Value.Kind = P.Sensitive then
               --  Never the length: it is part of the secret.
               Desktop_Logs.Write ("desktop: clipboard offer entry=" &
                 Name'Image & " kind=sensitive" & LF);
            else
               Desktop_Logs.Write ("desktop: clipboard offer entry=" &
                 Name'Image & " kind=ordinary text=" &
                 Shape.Text_Length'Image & " typed=" &
                 (if Shape.CCL_Length > 0 then "yes" else "no") & LF);
            end if;
            return Offer_Reply ((DP.Success, P.Entry_Name (Name)));
         when CS.History_Full | CS.Names_Exhausted =>
            Desktop_Logs.Write ("desktop: clipboard offer refused reason=full" & LF);
            return Offer_Reply ((Status => DP.Resources_Exhausted));
      end case;
   end Handle_Offer;

   function Handle_Paste
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Focus : Unsigned_64; Focus_Owner : CuBit.Messages.Process_ID;
      Now : Unsigned_64) return CuBit.Messages.Message
   is
      Decoded : constant P.Paste_Decoding :=
        P.Decode_Paste (CuBit.Desktop_Messages.To_Wire (Request));
      Buf_Mem : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
      Meta : CS.Metadata;
      Outcome : CS.Paste_Outcome;
      Count : CS.Payload_Length;
      Cur : CS.Slot_Count;
      Src_Dom : DI.Domain_Identity;
      Dst_Dom : constant DI.Domain_Identity := Request.senderDomain;
      Item : CDP.Entry_Meta;
      Dom_Outcome : CDP.Paste_Outcome;
   begin
      if not Decoded.Accepted then
         return Paste_Reply ((Status => DP.Invalid_Request));
      end if;
      if Dst_Dom = DI.No_Domain then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=no-domain" & LF);
         return Paste_Refused (DP.Denied);
      end if;
      if DTD.Is_Locked then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=seat-locked" & LF);
         return Paste_Refused (DP.Denied);
      end if;
      if From = CuBit.Messages.No_Process or else Focus = 0 or else
        Unsigned_64 (Decoded.Value.Surface) /= Focus or else From /= Focus_Owner
      then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=not-focused" & LF);
         return Paste_Refused (DP.Denied);
      end if;
      --  Gate on a live hardware paste gesture (or explicit cross-domain
      --  authorization) BEFORE probing clipboard occupancy so an ungestured
      --  caller never even learns whether the clipboard is empty.
      if not G.Fresh (Tickets (G.Paste_Gesture),
                      G.Surface_Name (Decoded.Value.Surface),
                      G.Millisecond (Now))
        and then not Transfer.Live
      then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=no-gesture" & LF);
         return Paste_Refused (DP.Denied);
      end if;
      Cur := CS.Current (History);
      if CS."=" (Cur, 0) then
         declare
            Ignore_G : Boolean;
            pragma Warnings (Off, Ignore_G);
         begin
            G.Redeem (Tickets, G.Paste_Gesture, G.Surface_Name (Decoded.Value.Surface),
                      G.Millisecond (Now), Ignore_G);
         end;
         Desktop_Logs.Write ("desktop: clipboard paste empty" & LF);
         return Paste_Reply ((Status => DP.Bad_State));
      end if;
      Src_Dom := DI.From_Word (CS.Info (History, Cur).Owner_Domain);
      if Src_Dom = DI.No_Domain or else not DTD.Clipboard_Permitted (Src_Dom, Dst_Dom) then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=seat-isolated" & LF);
         return Paste_Refused (DP.Denied);
      end if;
      declare
         Raw_Rank : constant Unsigned_8 := CS.Info (History, Cur).Owner_Rank;
         Eff_Rank : constant CDP.Classification_Rank :=
           (if Natural (Raw_Rank) <= Natural (CDP.Classification_Rank'Last)
            then CDP.Classification_Rank (Raw_Rank)
            else CDP.Classification_Rank'Last);
      begin
         Item :=
           (Occupied     => True,
            Owner_Domain => Src_Dom,
            Owner_Rank   => Eff_Rank,
            Secret       => CS.Info (History, Cur).Kind = CS.Sensitive);
      end;
      CDP.Evaluate_Paste
        (Item          => Item,
         Dest_Domain   => Dst_Dom,
         Dest_Rank     => DTD.Rank_Of (Dst_Dom),
         Dest_Surface  => G.Surface_Name (Decoded.Value.Surface),
         Source_Frozen => DTD.Is_Frozen (Src_Dom),
         Dest_Frozen   => DTD.Is_Frozen (Dst_Dom),
         Gestures      => Tickets,
         Transfer      => Transfer,
         Now           => G.Millisecond (Now),
         Outcome       => Dom_Outcome,
         Strict_Prompt => Strict_Mode);
      if Dom_Outcome not in CDP.Allow_Same_Domain | CDP.Allow_Cross_Domain then
         Desktop_Logs.Write
           ("desktop: clipboard paste denied reason=" &
            (case Dom_Outcome is
                when CDP.Refuse_Frozen => "domain-frozen",
                when CDP.Refuse_Secret_Cross_Domain => "secret-cross-domain",
                when CDP.Refuse_Classification_Guard => "classification-guard",
                when CDP.Cross_Domain_Needs_Gesture => "cross-domain-confirm-needed",
                when others => "no-gesture") & LF);
         return Paste_Refused (DP.Denied);
      end if;
      --  Map the whole window first: a window too small for any entry is
      --  refused before an entry (maybe a secret) is consumed.
      CuBit.Memory_Loans.Map_Offered
        (From => From, Min_Bytes => P.Maximum_Payload, Writable => True,
         Mem => Buf_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired or else Mapped = System.Null_Address then
         Desktop_Logs.Write ("desktop: clipboard paste denied reason=window" & LF);
         return Paste_Reply ((Status => DP.Denied));
      end if;
      CS.Paste (History, CS.Millisecond (Now), To_Store (Decoded.Value.Target),
                [CS.Text_Form => True, CS.CCL_Form => Decoded.Value.Want_CCL],
                Meta, Staging, Outcome);
      if Outcome = CS.Delivered and then Dom_Outcome = CDP.Allow_Cross_Domain then
         DTD.Note_Cross_Paste (Src_Dom, Dst_Dom, DTD.Monotonic_Ms (Now));
      end if;
      if Outcome = CS.Delivered then
         Count := Meta.Shape.Type_Length + Meta.Shape.Text_Length +
           Meta.Shape.CCL_Length;
         declare
            Window : Window_Bytes
              with Import, Volatile, Address => Mapped;
         begin
            for I in 1 .. Count loop
               Window (I) := Staging (I);
            end loop;
         end;
      end if;
      Staging := [others => 0];
      CuBit.Memory_Loans.Close_Mapped (Buf_Mem);
      case Outcome is
         when CS.Delivered =>
            Desktop_Logs.Write ("desktop: clipboard paste entry=" &
              Meta.Name'Image & " kind=" & Kind_Text (Meta.Kind) &
              (if Meta.Kind = CS.Sensitive or else
                  Decoded.Value.Target = P.Sensitive
               then " consumed" else "") &
              (if Meta.Shape.CCL_Length > 0 then " typed" else "") & LF);
            return Paste_Reply
              ((DP.Success, P.Entry_Name (Meta.Name),
                (Type_Length => P.Type_Name_Length (Meta.Shape.Type_Length),
                 Text_Length => P.Payload_Length (Meta.Shape.Text_Length),
                 CCL_Length  => P.Payload_Length (Meta.Shape.CCL_Length)),
                To_Wire (Meta.Kind)));
         when CS.Nothing_Available =>
            Desktop_Logs.Write ("desktop: clipboard paste empty" & LF);
            return Paste_Reply ((Status => DP.Bad_State));
         when CS.Format_Refused =>
            return Paste_Reply ((Status => DP.Unsupported));
      end case;
   end Handle_Paste;

   function Guest_Reply
     (Label : Unsigned_32; W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0;
      Len   : Unsigned_8 := 0) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => W0, 1 => W1, others => 0],
         senderDomain => <>);
   end Guest_Reply;

   function Handle_Host_Push_Text
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Now  : Unsigned_64) return CuBit.Messages.Message
   is
      Len          : constant Unsigned_64 := Request.words (0);
      Buf_Mem      : MO.Memory := MO.No_Memory;
      Mapped       : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired     : Boolean;
      Shape        : CS.Layout;
      Name         : CS.Entry_Name;
      Outcome      : CS.Offer_Outcome;
   begin
      if Request.senderDomain /= DI.System_Domain or else DTD.Is_Locked then
         return Guest_Reply (GCP.Reply_Denied);
      end if;
      if Request.tag.length < 1 or else Len = 0
        or else Len > Unsigned_64 (CS.Maximum_Payload)
      then
         return Guest_Reply (GCP.Reply_Err);
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From => From, Min_Bytes => Len, Writable => False,
         Mem => Buf_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired or else Mapped = System.Null_Address then
         return Guest_Reply (GCP.Reply_Denied);
      end if;
      declare
         Count  : constant CS.Payload_Length := CS.Payload_Length (Len);
         Window : Window_Bytes with Import, Volatile, Address => Mapped;
      begin
         for I in 1 .. Count loop
            Staging (I) := Window (I);
         end loop;
         CuBit.Memory_Loans.Close_Mapped (Buf_Mem);
         Shape := (Type_Length => 0, Text_Length => Count, CCL_Length => 0);
         --  Host clipboard text enters as Ordinary, unranked (Owner_Rank = 0),
         --  System_Domain. Guest apps still require a live Ctrl+V gesture to paste.
         CS.Offer
           (History, CS.Source_Identity (CuBit.Messages.To_Word (From)),
            CS.Millisecond (Now), CS.Ordinary, Shape, Staging, Name, Outcome,
            Owner_Domain => DI.To_Word (DI.System_Domain),
            Owner_Rank   => 0);
         Staging := [others => 0];
      end;
      if Outcome = CS.Stored then
         Last_Host_Entry := Name;
         Desktop_Logs.Write ("desktop: host clipboard push entry=" &
           Name'Image & " bytes=" & Len'Image & LF);
         return Guest_Reply (GCP.Reply_OK, W0 => Unsigned_64 (Name), Len => 1);
      else
         return Guest_Reply (GCP.Reply_Err);
      end if;
   end Handle_Host_Push_Text;

   function Handle_Host_Poll_Guest
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message)
      return CuBit.Messages.Message
   is
      Last_Seen    : constant CS.Entry_Name :=
        (if Request.tag.length >= 1 then CS.Entry_Name (Request.words (0)) else CS.No_Entry);
      Cur          : CS.Slot_Count;
      Meta         : CS.Metadata;
      Buf_Mem      : MO.Memory := MO.No_Memory;
      Mapped       : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired     : Boolean;
   begin
      if Request.senderDomain /= DI.System_Domain or else DTD.Is_Locked then
         return Guest_Reply (GCP.Reply_Denied);
      end if;
      Cur := CS.Current (History);
      if CS."=" (Cur, 0) then
         return Guest_Reply (GCP.Reply_Nothing_New);
      end if;
      Meta := CS.Info (History, Cur);
      --  Security boundary (never relaxed):
      --  1. Never export Sensitive (secret) clipboard items to the VM host.
      --  2. Never export classified (Owner_Rank > 0) domain entries to the host.
      --  3. Never echo host-originated items back to the host.
      if Meta.Kind = CS.Sensitive
        or else Meta.Owner_Rank > 0
        or else Meta.Name = Last_Host_Entry
        or else Meta.Name = Last_Seen
        or else Meta.Shape.Text_Length = 0
      then
         return Guest_Reply (GCP.Reply_Nothing_New);
      end if;
      declare
         Text_Start : constant CS.Payload_Length := Meta.Shape.Type_Length;
         Text_Len   : constant CS.Payload_Length := Meta.Shape.Text_Length;
      begin
         CuBit.Memory_Loans.Map_Offered
           (From => From, Min_Bytes => Unsigned_64 (Text_Len), Writable => True,
            Mem => Buf_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
         if not Acquired or else Mapped = System.Null_Address then
            return Guest_Reply (GCP.Reply_Denied);
         end if;
         declare
            Window : Window_Bytes with Import, Volatile, Address => Mapped;
         begin
            for I in 1 .. Text_Len loop
               Window (I) := CS.Byte (History, Cur, Text_Start + I);
            end loop;
         end;
         CuBit.Memory_Loans.Close_Mapped (Buf_Mem);
         return Guest_Reply
           (GCP.Reply_OK,
            W0  => Unsigned_64 (Meta.Name),
            W1  => Unsigned_64 (Text_Len),
            Len => 2);
      end;
   end Handle_Host_Poll_Guest;

   function Handle
     (From        : CuBit.Messages.Process_ID;
      Request     : CuBit.Messages.Message;
      Focus       : Unsigned_64;
      Focus_Owner : CuBit.Messages.Process_ID;
      Now         : Unsigned_64) return CuBit.Messages.Message is
   begin
      if Request.tag.label = P.Offer_Label then
         return Handle_Offer (From, Request, Focus, Focus_Owner, Now);
      elsif Request.tag.label = GCP.Op_Host_Push_Text then
         return Handle_Host_Push_Text (From, Request, Now);
      elsif Request.tag.label = GCP.Op_Host_Poll_Guest then
         return Handle_Host_Poll_Guest (From, Request);
      else
         return Handle_Paste (From, Request, Focus, Focus_Owner, Now);
      end if;
   end Handle;

   procedure Paste_From_Manager
     (Slot : Clipboard_Store.Slot_Index; Focus : Unsigned_64;
      Now : Unsigned_64; Done : out Boolean) is
   begin
      CS.Promote (History, Slot, Done);
      if Done and then Focus /= 0 then
         G.Issue (Tickets, G.Paste_Gesture, G.Surface_Name (Focus),
                  G.Millisecond (Now));
      end if;
   end Paste_From_Manager;

   function Expire (Now : Unsigned_64) return Boolean is
      Before : constant CS.Millisecond :=
        CS.Next_Deadline (History, CS.Millisecond'Last);
   begin
      if CS.Millisecond (Now) < Before then
         return False;
      end if;
      CS.Expire (History, CS.Millisecond (Now));
      Desktop_Logs.Write ("desktop: clipboard secret expired" & LF);
      return True;
   end Expire;

   function Next_Deadline (Otherwise : Unsigned_64) return Unsigned_64 is
     (Unsigned_64 (CS.Next_Deadline (History, CS.Millisecond (Otherwise))));

   procedure Toggle_Pin (Slot : Clipboard_Store.Slot_Index) is
      Done : Boolean;
   begin
      CS.Set_Pinned (History, Slot, not CS.Info (History, Slot).Pinned, Done);
   end Toggle_Pin;

   procedure Delete (Slot : Clipboard_Store.Slot_Index) is
   begin
      CS.Delete (History, Slot);
   end Delete;

   procedure Clear is
   begin
      CS.Clear (History);
   end Clear;

   function Slot_Domain
     (Slot : Clipboard_Store.Slot_Index) return Domain_Identities.Domain_Identity is
     (DI.From_Word (CS.Info (History, Slot).Owner_Domain));

   procedure Authorize_Cross_Domain_Transfer
     (Source         : Domain_Identities.Domain_Identity;
      Dest           : Domain_Identities.Domain_Identity;
      Surface        : Unsigned_64;
      Guard_Approved : Boolean;
      Now            : Unsigned_64)
   is
   begin
      if Source /= DI.No_Domain and then Dest /= DI.No_Domain
        and then Source /= Dest and then Surface /= 0
      then
         CDP.Issue_Transfer_Token
           (Transfer, Source, Dest, G.Surface_Name (Surface),
            Guard_Approved, G.Millisecond (Now));
      end if;
   end Authorize_Cross_Domain_Transfer;

   procedure Set_Strict_Prompt (Enabled : Boolean) is
   begin
      Strict_Mode := Enabled;
   end Set_Strict_Prompt;

   function Strict_Prompt return Boolean is (Strict_Mode);
end Desktop_Clipboard;
