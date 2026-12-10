------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Domains - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Messages;

package body CuBit.Handles.Domains is
   package K renames CuBit.Handles.Kernel;
   package DI renames Domain_Identities;

   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   function Decode_Outcome (W : Unsigned_64) return ABI.Outcome is
     (case W is
         when 0  => ABI.Done,
         when 1  => ABI.Not_Authorized,
         when 2  => ABI.Invalid_Label,
         when 3  => ABI.Invalid_Domain,
         when 4  => ABI.Domain_Full,
         when 5  => ABI.Parent_Invalid,
         when 6  => ABI.Depth_Exceeded,
         when 7  => ABI.Shield_Downgrade,
         when 8  => ABI.Generation_Exhausted,
         when 9  => ABI.Not_Frozen,
         when 10 => ABI.Parent_Not_Active,
         when 11 => ABI.Invalid_Target,
         when 12 => ABI.Already_Started,
         when 13 => ABI.Invalid_Endpoint,
         when 14 => ABI.Policy_Conflict,
         when others => ABI.Invalid_Domain);

   function From_Wire_State (S : ABI.Wire_Domain_State) return Domain_State_Kind is
     (case S is
         when ABI.State_Unused   => Unused,
         when ABI.State_Active   => Active,
         when ABI.State_Frozen   => Frozen,
         when ABI.State_Revoking => Revoking,
         when ABI.State_Dead     => Dead);

   procedure Raw_Call
     (Authority : Domain;
      Label     : Unsigned_32;
      W0, W1    : Unsigned_64 := 0;
      Msg       : out CuBit.Messages.Message;
      Readable  : out Boolean);

   procedure Raw_Call
     (Authority : Domain;
      Label     : Unsigned_32;
      W0, W1    : Unsigned_64 := 0;
      Msg       : out CuBit.Messages.Message;
      Readable  : out Boolean)
   is
      Result : Unsigned_64;
   begin
      Msg := CuBit.Messages.NULL_MESSAGE;
      Msg.tag.label := Label;
      Msg.tag.length := 4;
      Msg.words := [W0, W1, 0, 0];
      Result := K.Call (K.Call_Endpoint, K.Word (Authority),
                        Address_Word (Msg'Address), 0,
                        CuBit.Messages.Wait_Forever);
      Readable := Result /= 0 and then Result /= Unsigned_64'Last;
   end Raw_Call;

   function Create
     (Authority : Domain;
      Parent    : Domain_ID := DI.No_Domain;
      Shielded  : Boolean := False) return Create_Result
   is
      Flags : constant ABI.Create_Flags :=
        (if Shielded then ABI.Flag_Shielded else ABI.No_Flags);
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
      Outc     : ABI.Outcome;
   begin
      Raw_Call (Authority, ABI.Create_Label,
                DI.To_Word (Parent), Unsigned_64 (Flags), Msg, Readable);
      if not Readable then
         return (Outcome => ABI.Not_Authorized, Domain => DI.No_Domain);
      end if;
      Outc := Decode_Outcome (Msg.words (0));
      if ABI."=" (Outc, ABI.Done) then
         return (Outcome => Outc, Domain => DI.From_Word (Msg.words (1)));
      else
         return (Outcome => Outc, Domain => DI.No_Domain);
      end if;
   end Create;

   function Bind_Process
     (Authority : Domain;
      Child     : Process;
      Target    : Domain_ID) return ABI.Outcome
   is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Bind_Process_Label,
                K.Word (Child), DI.To_Word (Target), Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Bind_Process;

   function Freeze (Authority : Domain; Target : Domain_ID) return ABI.Outcome is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Freeze_Label, DI.To_Word (Target), 0, Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Freeze;

   function Unfreeze (Authority : Domain; Target : Domain_ID) return ABI.Outcome is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Unfreeze_Label, DI.To_Word (Target), 0, Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Unfreeze;

   function Revoke (Authority : Domain; Target : Domain_ID) return ABI.Outcome is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Revoke_Label, DI.To_Word (Target), 0, Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Revoke;

   function Mark_Broker
     (Authority : Domain;
      Target    : Endpoint) return ABI.Outcome
   is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Mark_Broker_Label, K.Word (Target), 0, Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Mark_Broker;

   function Create_Bridge
     (Authority   : Domain;
      Target      : Endpoint;
      Peer_Domain : Domain_ID) return ABI.Outcome
   is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
   begin
      Raw_Call (Authority, ABI.Create_Bridge_Label,
                K.Word (Target), DI.To_Word (Peer_Domain), Msg, Readable);
      return (if Readable then Decode_Outcome (Msg.words (0)) else ABI.Not_Authorized);
   end Create_Bridge;

   function Inspect
     (Authority : Domain;
      Target    : Domain_ID := DI.No_Domain) return Inspection
   is
      Msg      : CuBit.Messages.Message;
      Readable : Boolean;
      Outc     : ABI.Outcome;
      Info     : ABI.Inspect_Info;
   begin
      Raw_Call (Authority, ABI.Inspect_Label, DI.To_Word (Target), 0, Msg, Readable);
      if not Readable then
         return (Outcome => ABI.Not_Authorized, others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (0));
      if not ABI."=" (Outc, ABI.Done) then
         return (Outcome => Outc, others => <>);
      end if;
      Info := ABI.Unpack_Inspect (Msg.words (2));
      return
        (Outcome  => Outc,
         Identity => DI.From_Word (Msg.words (1)),
         Parent   => DI.From_Word (Msg.words (3)),
         State    => From_Wire_State (Info.State),
         Shielded => Info.Shielded,
         Depth    => Domain_Depth (Info.Depth),
         Epoch    => Domain_Epoch_Number (Info.Epoch));
   end Inspect;

end CuBit.Handles.Domains;
