------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Strongly-typed administrative codec for filesystem OP_SET_ACL requests.
--
--  @description
--  Eliminates raw message-word packing across devmgr, procmgr, and test
--  probes. Every filesystem access-profile request names a non-null target
--  Process_ID, an explicit non-No_Domain Domain_Identity, and either an
--  explicit Bootstrap_Wildcard or a bounded Scoped_Entries count (1 ..
--  Maximum_Entries). filesystem.svc decodes requests through the paired
--  Decode_Set_Access_Profile and rejects No_Domain or malformed frames with
--  REPLY_ERR (no silent domain fallback or hidden ordering dependencies).
------------------------------------------------------------------------------
with CuBit.File_Access;
with CuBit.Process_IDs;
with Domain_Identities;

package CuBit.Filesystems.Access_Control with
   SPARK_Mode => On
is
   use type CuBit.Messages.Protocol_Flags;
   use type CuBit.Process_IDs.Process_ID;
   use type Domain_Identities.Domain_Identity;

   Request_Words : constant Unsigned_8 := 4;

   subtype Scope_Entry_Count is
     Positive range 1 .. CuBit.File_Access.Maximum_Entries;
   subtype Entry_Count_Range is
     Natural range 0 .. CuBit.File_Access.Maximum_Entries;

   type Profile_Kind is (Bootstrap_Wildcard, Scoped_Entries);

   type Decoded_Request (Valid : Boolean := False) is record
      case Valid is
         when True =>
            Target      : CuBit.Process_IDs.Process_ID :=
              CuBit.Process_IDs.No_Process;
            Domain      : Domain_Identities.Domain_Identity :=
              Domain_Identities.No_Domain;
            Kind        : Profile_Kind := Scoped_Entries;
            Entry_Count : Entry_Count_Range := 0;
         when False =>
            null;
      end case;
   end record;

   function Set_Scoped_Profile_Request
     (Target      : CuBit.Process_IDs.Process_ID;
      Domain      : Domain_Identities.Domain_Identity;
      Entry_Count : Scope_Entry_Count) return CuBit.Messages.Message
     with Pre  => Target /= CuBit.Process_IDs.No_Process
                  and then Domain /= Domain_Identities.No_Domain,
          Post => Set_Scoped_Profile_Request'Result.tag.label = OP_SET_ACL
                  and then Set_Scoped_Profile_Request'Result.tag.length =
                             Request_Words
                  and then Set_Scoped_Profile_Request'Result.tag.protocol = 0
                  and then Set_Scoped_Profile_Request'Result.tag.reserved = 0
                  and then Set_Scoped_Profile_Request'Result.words (0) =
                             CuBit.Process_IDs.To_Word (Target)
                  and then Set_Scoped_Profile_Request'Result.words (1) =
                             Unsigned_64 (Entry_Count)
                  and then Set_Scoped_Profile_Request'Result.words (2) =
                             Domain_Identities.To_Word (Domain)
                  and then Set_Scoped_Profile_Request'Result.words (3) = 0;

   function Set_Bootstrap_Wildcard_Request
     (Target : CuBit.Process_IDs.Process_ID;
      Domain : Domain_Identities.Domain_Identity :=
        Domain_Identities.System_Domain) return CuBit.Messages.Message
     with Pre  => Target /= CuBit.Process_IDs.No_Process
                  and then Domain /= Domain_Identities.No_Domain,
          Post => Set_Bootstrap_Wildcard_Request'Result.tag.label = OP_SET_ACL
                  and then Set_Bootstrap_Wildcard_Request'Result.tag.length =
                             Request_Words
                  and then Set_Bootstrap_Wildcard_Request'Result.tag.protocol = 0
                  and then Set_Bootstrap_Wildcard_Request'Result.tag.reserved = 0
                  and then Set_Bootstrap_Wildcard_Request'Result.words (0) =
                             CuBit.Process_IDs.To_Word (Target)
                  and then Set_Bootstrap_Wildcard_Request'Result.words (1) = 0
                  and then Set_Bootstrap_Wildcard_Request'Result.words (2) =
                             Domain_Identities.To_Word (Domain)
                  and then Set_Bootstrap_Wildcard_Request'Result.words (3) = 0;

   --  Encode a single File_Access wire entry (Wire_Entry_Bytes = 264 bytes),
   --  zero-padding all unused prefix bytes cleanly.
   procedure Encode_Single_Scope
     (Prefix : String;
      Rights : CuBit.File_Access.Rights_Set;
      Data   : out CuBit.File_Access.Wire_Bytes)
     with Pre => Data'First = 1
                 and then Data'Length = CuBit.File_Access.Wire_Entry_Bytes
                 and then Prefix'Length <=
                            CuBit.File_Access.Maximum_Prefix_Bytes
                 and then CuBit.File_Access.Valid_Path (Prefix);

   function Decode_Set_Access_Profile
     (Msg : CuBit.Messages.Message) return Decoded_Request
     with Post =>
       Decode_Set_Access_Profile'Result.Valid =
         (Msg.tag.label = OP_SET_ACL
          and then Msg.tag.length = Request_Words
          and then Msg.tag.protocol = 0
          and then Msg.tag.reserved = 0
          and then CuBit.Process_IDs.From_Word (Msg.words (0)) /=
                     CuBit.Process_IDs.No_Process
          and then Domain_Identities.From_Word (Msg.words (2)) /=
                     Domain_Identities.No_Domain
          and then Msg.words (1) <=
                     Unsigned_64 (CuBit.File_Access.Maximum_Entries)
          and then Msg.words (3) = 0)
       and then
       (if Decode_Set_Access_Profile'Result.Valid then
          Decode_Set_Access_Profile'Result.Target =
            CuBit.Process_IDs.From_Word (Msg.words (0))
          and then Decode_Set_Access_Profile'Result.Domain =
                     Domain_Identities.From_Word (Msg.words (2))
          and then Decode_Set_Access_Profile'Result.Entry_Count =
                     Entry_Count_Range (Msg.words (1))
          and then (Decode_Set_Access_Profile'Result.Kind = Bootstrap_Wildcard)
                   = (Decode_Set_Access_Profile'Result.Entry_Count = 0));

   procedure Lemma_Round_Trip_Scoped
     (Target      : CuBit.Process_IDs.Process_ID;
      Domain      : Domain_Identities.Domain_Identity;
      Entry_Count : Scope_Entry_Count)
     with Ghost,
          Pre  => Target /= CuBit.Process_IDs.No_Process
                  and then CuBit.Process_IDs.From_Word
                             (CuBit.Process_IDs.To_Word (Target)) = Target
                  and then Domain /= Domain_Identities.No_Domain,
          Post =>
            Decode_Set_Access_Profile
              (Set_Scoped_Profile_Request (Target, Domain, Entry_Count)) =
              (Valid       => True,
               Target      => Target,
               Domain      => Domain,
               Kind        => Scoped_Entries,
               Entry_Count => Entry_Count);

   procedure Lemma_Round_Trip_Wildcard
     (Target : CuBit.Process_IDs.Process_ID;
      Domain : Domain_Identities.Domain_Identity)
     with Ghost,
          Pre  => Target /= CuBit.Process_IDs.No_Process
                  and then CuBit.Process_IDs.From_Word
                             (CuBit.Process_IDs.To_Word (Target)) = Target
                  and then Domain /= Domain_Identities.No_Domain,
          Post =>
            Decode_Set_Access_Profile
              (Set_Bootstrap_Wildcard_Request (Target, Domain)) =
              (Valid       => True,
               Target      => Target,
               Domain      => Domain,
               Kind        => Bootstrap_Wildcard,
               Entry_Count => 0);
end CuBit.Filesystems.Access_Control;
