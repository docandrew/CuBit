------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Stateful hot-swap handoff and live block-driver endpoint rebinding for
--  filesystem.svc (HOTSWAP-001.3).
------------------------------------------------------------------------------
private package Fs_Server.Handoff is

   --  True once the predecessor has entered Quiesced_Standby or Committed.
   --  While True, mutating client requests are refused with REPLY_BUSY so
   --  no state diverges from the sealed handoff capsule.
   function isQuiesced return Boolean;

   --  True once Op_Handoff_Commit has been processed and the predecessor
   --  should exit its main loop cleanly.
   function shouldExitAfterCommit return Boolean;

   --  Op_Handoff_Export (16#0F50#): procmgr-only. Harvests dirty client
   --  pages, flushes admitted volumes, seals volumes/handles/gone/orphans/
   --  locks into a FIPS 180-4 SHA-384 Memory_Object capsule, enters
   --  Quiesced_Standby, and replies with a read-only capsule handle.
   procedure handleHandoffExport (sender : Process_ID; msg : Message);

   --  Op_Handoff_Export_Endpoints (16#0F51#): procmgr-only. Copies up to 4
   --  attached block-device endpoints per call starting at words (0).
   procedure handleHandoffExportEndpoints (sender : Process_ID; msg : Message);

   --  Op_Handoff_Adopt_Endpoints (16#0F52#): procmgr-only on successor.
   --  Receives up to 4 offered block-device endpoints starting at words (0).
   procedure handleHandoffAdoptEndpoints (sender : Process_ID; msg : Message);

   --  Op_Handoff_Adopt (16#0F53#): procmgr-only on successor. Verifies the
   --  SHA-384 sealed capsule, restores volumes/handles/locks/orphans/gone,
   --  re-opens block rings, and re-hydrates Open_Inodes from disk.
   procedure handleHandoffAdopt (sender : Process_ID; msg : Message);

   --  Op_Handoff_Resume (16#0F54#): procmgr-only rollback. Leaves
   --  Quiesced_Standby, revokes standby capsule, and resumes live service.
   procedure handleHandoffResume (sender : Process_ID; msg : Message);

   --  Op_Handoff_Commit (16#0F55#): procmgr-only commit. Marks terminal
   --  Committed, closes standby capsule, replies REPLY_OK, and exits.
   procedure handleHandoffCommit (sender : Process_ID; msg : Message);

   --  Fs_Attachments.Rebind_Label (16#0092#): devmgr/procmgr-only live
   --  block-driver hot-swap. Swaps a mounted volume's block endpoint and
   --  re-opens its block ring without closing a single open file handle.
   procedure handleRebindStorage (sender : Process_ID; msg : Message);

   --  Fs_Attachments.Flush_Label (16#0093#): devmgr/procmgr-only pre-swap
   --  flush barrier committing all dirty client & volume blocks cleanly.
   procedure handleFlushStorage (sender : Process_ID; msg : Message);

end Fs_Server.Handoff;
