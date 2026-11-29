------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Memory objects (IPC revision 2, S3a; Memory_Object_ABI): zeroed frames
--  that handles name, charged to the process that created them.
--
--  @description
--  Create gives a new object of Pages zeroed pages (at most
--  ABI.Maximum_Pages, 1 GiB), charged to this process, and its root handle
--  (with Revoke, which no copy carries). Describe reports a handle and its
--  object, current or stale. Close gives the handle up; the last one's
--  close releases the frames, as does this process's exit.
--
--  Not yet (S3a path 1): mapping, adoption, copies (Grant), Seal and
--  execute; Create refuses Execute and Grant.
------------------------------------------------------------------------------
pragma Ada_2022;
with Memory_Object_ABI;

package CuBit.Handles.Memory_Objects is

   package ABI renames Memory_Object_ABI;

   type Memory is private;
   No_Memory : constant Memory;

   function Valid (Item : Memory) return Boolean;

   --  This process's own process handle (the launcher's "self-process"),
   --  the authority Create takes.
   function Own_Process return Process;

   --  A new object of Pages pages; Writable: the root may write.
   function Create (Self : Process; Pages : ABI.Page_Count; Writable : Boolean;
                    Item : out Memory) return ABI.Outcome;

   --  What Describe answers (ABI.Handle_View or ABI.Counts_View): the
   --  reply's words 1 .. 3, as Memory_Object_ABI describes them.
   type Description is record
      Value, Mapping, Flags : Unsigned_64 := 0;
   end record;

   function Describe (Item : Memory; View : Unsigned_64; Result : out Description)
     return ABI.Outcome;

   function Close (Item : Memory) return Boolean;

   function Word_Of (Item : Memory) return Unsigned_64;

private
   type Memory is new Word_Holder;
   No_Memory : constant Memory := (Word => Capability_ABI.No_Handle);
end CuBit.Handles.Memory_Objects;
