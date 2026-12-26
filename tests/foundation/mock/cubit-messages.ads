------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture: Pure-Types CuBit.Messages
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Capability_ABI;
with CuBit.Handles;
with CuBit.Process_IDs;
with Domain_Identities;

package CuBit.Messages is

   Wait_Forever : constant Unsigned_64 := Unsigned_64'Last;

   type Activity_Result is (Work_Available, Deadline_Reached, Unavailable);

   type Protocol_Flags is new Capability_ABI.Protocol_Flags;
   type IPC_Flags is new Capability_ABI.IPC_Flags;
   No_IPC_Flags : constant IPC_Flags := (others => False);

   type MessageTag is record
      label    : Unsigned_32 := 0;
      length   : Unsigned_8  := 0;
      protocol : Protocol_Flags := 0;
      ipc      : IPC_Flags := No_IPC_Flags;
      reserved : Unsigned_16 := 0;
   end record;

   NULL_TAG : constant MessageTag :=
     (label => 0, length => 0, protocol => 0, ipc => No_IPC_Flags, reserved => 0);

   type MessageWords is array (0 .. 3) of Unsigned_64;

   type Message is record
      tag          : MessageTag := NULL_TAG;
      authorityTag : Unsigned_64 := 0;
      words        : MessageWords := [others => 0];
      senderDomain : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
   end record;

   NULL_MESSAGE : constant Message := (others => <>);

   subtype Process_ID is CuBit.Process_IDs.Process_ID;
   No_Process : Process_ID renames CuBit.Process_IDs.No_Process;
   function "=" (Left, Right : Process_ID) return Boolean
     renames CuBit.Process_IDs."=";
   function To_Word (Process : Process_ID) return Unsigned_64
     renames CuBit.Process_IDs.To_Word;
   function From_Word (Word : Unsigned_64) return Process_ID
     renames CuBit.Process_IDs.From_Word;
   function Is_Process (Process : Process_ID) return Boolean
     renames CuBit.Process_IDs.Is_Process;

   function capCall
     (target : CuBit.Handles.Endpoint; msg : in out Message; Deadline : Unsigned_64)
      return MessageTag;

end CuBit.Messages;
