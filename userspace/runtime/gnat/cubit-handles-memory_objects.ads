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
--  (with Revoke, which no copy carries). Map maps it into this process's
--  address space in [72 TiB, 72 TiB + 256 GiB); Unmap removes the mapping
--  after a covering TLB round. Adopt reserves the object's pages in the
--  holder's memory account so the object survives its creator's exit;
--  Unadopt gives that adoption back. Revoke advances the object's generation
--  and swaps all older-generation mappings to a read-only zero page.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Memory_Object_ABI;

package CuBit.Handles.Memory_Objects is

   package ABI renames Memory_Object_ABI;

   type Memory is private;
   No_Memory : constant Memory;

   function Valid (Item : Memory) return Boolean;

   --  This process's own process handle (the launcher's "self-process"),
   --  the authority Create takes. Boot services without Startup_Tables
   --  register their self-process handle once via Use_Self_Process.
   procedure Use_Self_Process (Authority : Process);
   function Own_Process return Process;

   --  A new object of Pages pages; Writable: the root may write;
   --  Grant: the root may be copied (via Derive or IPC Call_With/Reply_With).
   function Create (Self : Process; Pages : ABI.Page_Count; Writable : Boolean;
                    Item : out Memory; Grant : Boolean := False) return ABI.Outcome;

   --  Wrap caller-owned RAM pages (e.g. a DMA buffer) as a pinned memory
   --  object. Cannot be adopted; unpins automatically on revoke/close/exit.
   function Wrap_Owned (Self : Process; Base : System.Address; Pages : ABI.Page_Count;
                        Writable : Boolean; Item : out Memory; Grant : Boolean := False)
     return ABI.Outcome;

   --  Number of pages in Item (0 if invalid or ended).
   function Page_Count_Of (Item : Memory) return Unsigned_64;

   --  Map the object into this process's address space. Address is the base
   --  virtual address on Done, Null_Address otherwise.
   function Map (Item : Memory; Writable : Boolean; Address : out System.Address)
     return ABI.Outcome;

   --  Remove this handle's mapping (after a covering TLB round).
   function Unmap (Item : Memory) return ABI.Outcome;

   --  Adopt this object (charged to this process's memory account so it
   --  survives the creator's exit).
   function Adopt (Item : Memory) return ABI.Outcome;

   --  Give back this handle's adoption charge.
   function Unadopt (Item : Memory) return ABI.Outcome;

   --  Revoke all copies and swap all older-generation mappings to zeroes
   --  (requires RIGHT_REVOKE, which only the root holds).
   function Revoke (Item : Memory) return ABI.Outcome;

   --  Build a derivation to copy this memory handle with Kept rights (in
   --  IPC.Copied or Control.Derive).
   function Copy (Item : Memory; Kept : Rights) return Derivation;

   --  Wrap a received handle word (e.g. from IPC.Take_Offered or Call_With).
   function From_Word (Word : Unsigned_64) return Memory;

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
