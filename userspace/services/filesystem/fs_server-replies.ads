------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Answers of the filesystem service: messages, queue entries, wakes; client memory.
------------------------------------------------------------------------------
private package Fs_Server.Replies is

   --  The queue of a client, if it opened one.
   function queueOf (owner : Process_ID) return Client_Queue_Count;

   --  Publish the namespace generation in queue q's page.
   procedure publishNamespace (q : Client_Queue_Index);

   --  Move the namespace generation on, before the change it announces.
   --  owner: only that client's access changes (its policy), so only its
   --  queue needs the new value; No_Process: every client's.
   procedure bumpNamespace (owner : Process_ID := No_Process);

   --  Answer queue q's held wake request (its saved reply capability is
   --  consumed whether or not the client still waits for it).
   procedure answerWake (q : Client_Queue_Index; label : Unsigned_32);

   --  Answer the entry being handled on its queue, and answer the client's
   --  held wake request, if any.
   procedure answerEntry
     (label : Unsigned_32; word0, word1 : Unsigned_64; rights : Unsigned_32 := 0);

   --  Map an offered CAP_MEMORY loan from the current direct request, or
   --  return the checked transfer arena range on the client queue path.
   procedure acquireClientMemory
     (sender     : Process_ID;
      byteLength : Unsigned_64;
      writable   : Boolean;
      address    : out System.Address;
      success    : out Boolean);

   procedure returnClientMemory (success : out Boolean);

   --  Send a reply with the given label and word0 value (on the entry's
   --  queue while one is handled).
   procedure sendReply
     (dest   : Process_ID;
      label  : Unsigned_32;
      word0  : Unsigned_64);

end Fs_Server.Replies;
