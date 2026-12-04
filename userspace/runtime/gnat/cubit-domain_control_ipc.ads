------------------------------------------------------------------------------
--  CuBit Runtime Library
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Zero-boilerplate IPC bridge between proved Domain_Control_ABI codecs and
--  CuBit.Messages.Message.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with Domain_Control_ABI;

package CuBit.Domain_Control_IPC is
   package DCA renames Domain_Control_ABI;

   function To_Message (E : DCA.Encoded_Control) return Message is
     ((tag => (label    => E.Label,
               length   => Unsigned_8 (E.Length),
               protocol => 0,
               ipc      => No_IPC_Flags,
               reserved => 0),
       authorityTag => 0,
       words => [0 => E.Words (0), 1 => E.Words (1),
                 2 => E.Words (2), 3 => E.Words (3)],
       senderDomain => No_Domain));

   function Words_Of (M : Message) return DCA.Wire_Words is
     ([0 => M.words (0), 1 => M.words (1),
       2 => M.words (2), 3 => M.words (3)]);

end CuBit.Domain_Control_IPC;
