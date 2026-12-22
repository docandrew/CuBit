------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
package body CuBit.Filesystems.Access_Control with
   SPARK_Mode => On
is
   function Set_Scoped_Profile_Request
     (Target      : CuBit.Process_IDs.Process_ID;
      Domain      : Domain_Identities.Domain_Identity;
      Entry_Count : Scope_Entry_Count) return CuBit.Messages.Message
   is
   begin
      return
        (tag          => (label    => OP_SET_ACL,
                          length   => Request_Words,
                          protocol => 0,
                          ipc      => <>,
                          reserved => 0),
         authorityTag => 0,
         words        => (0 => CuBit.Process_IDs.To_Word (Target),
                          1 => Unsigned_64 (Entry_Count),
                          2 => Domain_Identities.To_Word (Domain),
                          3 => 0),
         senderDomain => <>);
   end Set_Scoped_Profile_Request;

   function Set_Bootstrap_Wildcard_Request
     (Target : CuBit.Process_IDs.Process_ID;
      Domain : Domain_Identities.Domain_Identity :=
        Domain_Identities.System_Domain) return CuBit.Messages.Message
   is
   begin
      return
        (tag          => (label    => OP_SET_ACL,
                          length   => Request_Words,
                          protocol => 0,
                          ipc      => <>,
                          reserved => 0),
         authorityTag => 0,
         words        => (0 => CuBit.Process_IDs.To_Word (Target),
                          1 => 0,
                          2 => Domain_Identities.To_Word (Domain),
                          3 => 0),
         senderDomain => <>);
   end Set_Bootstrap_Wildcard_Request;

   procedure Encode_Single_Scope
     (Prefix : String;
      Rights : CuBit.File_Access.Rights_Set;
      Data   : out CuBit.File_Access.Wire_Bytes)
   is
      Len : constant Natural := Prefix'Length;
   begin
      Data := (others => 0);
      Data (1) := CuBit.File_Access.Rights_To_Wire (Rights);
      Data (2) := Unsigned_8 (Len mod 256);
      Data (3) := Unsigned_8 (Len / 256);
      for Offset in 1 .. Len loop
         Data (CuBit.File_Access.Wire_Header_Bytes + Offset) :=
           Unsigned_8 (Character'Pos (Prefix (Prefix'First + (Offset - 1))));
      end loop;
   end Encode_Single_Scope;

   function Decode_Set_Access_Profile
     (Msg : CuBit.Messages.Message) return Decoded_Request
   is
      Target : constant CuBit.Process_IDs.Process_ID :=
        CuBit.Process_IDs.From_Word (Msg.words (0));
      Domain : constant Domain_Identities.Domain_Identity :=
        Domain_Identities.From_Word (Msg.words (2));
      Count_Raw : constant Unsigned_64 := Msg.words (1);
      Count     : Entry_Count_Range;
   begin
      if Msg.tag.label /= OP_SET_ACL
        or else Msg.tag.length /= Request_Words
        or else Msg.tag.protocol /= 0
        or else Msg.tag.reserved /= 0
        or else Target = CuBit.Process_IDs.No_Process
        or else Domain = Domain_Identities.No_Domain
        or else Count_Raw > Unsigned_64 (CuBit.File_Access.Maximum_Entries)
        or else Msg.words (3) /= 0
      then
         return (Valid => False);
      end if;

      Count := Entry_Count_Range (Count_Raw);
      if Count = 0 then
         return (Valid       => True,
                 Target      => Target,
                 Domain      => Domain,
                 Kind        => Bootstrap_Wildcard,
                 Entry_Count => 0);
      else
         return (Valid       => True,
                 Target      => Target,
                 Domain      => Domain,
                 Kind        => Scoped_Entries,
                 Entry_Count => Count);
      end if;
   end Decode_Set_Access_Profile;

   procedure Lemma_Round_Trip_Scoped
     (Target      : CuBit.Process_IDs.Process_ID;
      Domain      : Domain_Identities.Domain_Identity;
      Entry_Count : Scope_Entry_Count)
   is
      pragma Unreferenced (Target, Entry_Count);
   begin
      Domain_Identities.Lemma_From_To_Word (Domain);
   end Lemma_Round_Trip_Scoped;

   procedure Lemma_Round_Trip_Wildcard
     (Target : CuBit.Process_IDs.Process_ID;
      Domain : Domain_Identities.Domain_Identity)
   is
      pragma Unreferenced (Target);
   begin
      Domain_Identities.Lemma_From_To_Word (Domain);
   end Lemma_Round_Trip_Wildcard;
end CuBit.Filesystems.Access_Control;
