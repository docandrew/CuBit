-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- @summary
-- ccl-build.app's native signing step on CuBit (SIGN-001 slice 5):
-- hashes the built ELF payload locally with SHA-384, calls secrets.svc's
-- Sign_Program_Operation over IPC (the P-384 private key NEVER leaves
-- secrets.svc), and writes Payload || Trailer to Output.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with Interfaces.C;
with Interfaces.C.Strings;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with CuBit.Secrets_Protocol;
with CuBit.Signed_Admission;
with CuBit.Signed_Admission.Envelopes;

package body Build_Signing is

   package S_P renames CuBit.Secrets_Protocol;
   package SA renames CuBit.Signed_Admission;
   use type Ada.Streams.Stream_Element_Offset;
   use type Ada.Streams.Stream_IO.Count;
   use type Interfaces.C.long;
   use type SA.Envelopes.Parse_Status;

   --  CuBit kernel ABI constants (Endpoint_ABI / Memory_Object_ABI / Capability_ABI).
   Call_Endpoint_Syscall : constant Unsigned_64 := 1;
   Close_Handle_Syscall  : constant Unsigned_64 := 6;
   Forever_Deadline      : constant Unsigned_64 := Unsigned_64'Last;
   Syscall_Failed        : constant Unsigned_64 := Unsigned_64'Last;

   Mem_Create_Label   : constant Unsigned_32 := 16#1001#;
   Mem_Map_Label      : constant Unsigned_32 := 16#1003#;
   Mem_Revoke_Label   : constant Unsigned_32 := 16#1005#;
   Mem_Create_Words   : constant Unsigned_8 := 3;
   Mem_Map_Words      : constant Unsigned_8 := 2;
   Mem_Revoke_Words   : constant Unsigned_8 := 0;
   Mem_Reply_Words    : constant Unsigned_8 := 4;
   Mem_Outcome_Done   : constant Unsigned_64 := 1;
   Mem_Map_Read_Write : constant Unsigned_64 := 2;
   Mem_Right_Read     : constant Unsigned_64 := 1;
   Mem_Right_Write    : constant Unsigned_64 := 2;
   Mem_Right_Grant    : constant Unsigned_64 := 8;

   Cap_Copy_Handle    : constant Unsigned_64 := 4;
   Cap_Right_Read     : constant Unsigned_64 := 1;
   Cap_Right_Write    : constant Unsigned_64 := 2;

   type Message_Words is array (0 .. 3) of Unsigned_64;
   type Kernel_Message is record
      Label         : Unsigned_32 := 0;
      Length        : Unsigned_8 := 0;
      Flags         : Unsigned_8 := 0;
      Reserved      : Unsigned_16 := 0;
      Authority     : Unsigned_64 := 0;
      Words         : Message_Words := [others => 0];
      Sender_Domain : Unsigned_64 := 0;
   end record;
   for Kernel_Message use record
      Label         at 0 range 0 .. 31;
      Length        at 4 range 0 .. 7;
      Flags         at 5 range 0 .. 7;
      Reserved      at 6 range 0 .. 15;
      Authority     at 8 range 0 .. 63;
      Words         at 16 range 0 .. 255;
      Sender_Domain at 48 range 0 .. 63;
   end record;
   pragma Compile_Time_Error (Kernel_Message'Size /= 56 * 8, "IPC message size mismatch");

   --  Capability_ABI.Transfer_List layout: 7 header words + 64 * 6 derivation words + 64 received words.
   Transfer_Words : constant := 7 + 64 * 6 + 64;
   type Transfer_List_Buf is array (0 .. Transfer_Words - 1) of Unsigned_64;

   function c_startup_endpoint (Name : Interfaces.C.Strings.chars_ptr) return Unsigned_64
     with Import, Convention => C, External_Name => "cubit_startup_endpoint";
   function c_startup_self_process return Unsigned_64
     with Import, Convention => C, External_Name => "cubit_startup_self_process";
   function c_kernel_call
     (Number, A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64
     with Import, Convention => C, External_Name => "cubit__kernel_calls__call";
   function c_time (T : System.Address) return Interfaces.C.long
     with Import, Convention => C, External_Name => "time";

   function Addr_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (To_Integer (A)));

   type Bytes_Access is access SPARKNaCl.Byte_Seq;
   procedure Free is new Ada.Unchecked_Deallocation (SPARKNaCl.Byte_Seq, Bytes_Access);

   function Read_All (Path : String) return Bytes_Access is
      F : Ada.Streams.Stream_IO.File_Type;
      Size : Ada.Streams.Stream_IO.Count;
      Buf : Bytes_Access := null;
   begin
      Ada.Streams.Stream_IO.Open (F, Ada.Streams.Stream_IO.In_File, Path);
      Size := Ada.Streams.Stream_IO.Size (F);
      if Size = 0 or else Unsigned_64 (Size) > Unsigned_64 (SA.Max_File_Length - SA.Envelopes.Max_Trailer_Length) then
         Ada.Streams.Stream_IO.Close (F);
         raise Signing_Unavailable with Path & ": file size outside SIGN-001 bounds";
      end if;
      Buf := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Size) - 1);
      declare
         Raw : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Size))
           with Import, Address => Buf.all'Address;
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         Ada.Streams.Stream_IO.Read (F, Raw, Last);
         Ada.Streams.Stream_IO.Close (F);
         if Last /= Raw'Last then
            Free (Buf);
            raise Signing_Unavailable with Path & ": short read";
         end if;
      end;
      return Buf;
   exception
      when Signing_Unavailable =>
         if Ada.Streams.Stream_IO.Is_Open (F) then
            Ada.Streams.Stream_IO.Close (F);
         end if;
         if Buf /= null then
            Free (Buf);
         end if;
         raise;
      when others =>
         if Ada.Streams.Stream_IO.Is_Open (F) then
            Ada.Streams.Stream_IO.Close (F);
         end if;
         if Buf /= null then
            Free (Buf);
         end if;
         raise Signing_Unavailable with "cannot read " & Path;
   end Read_All;

   procedure Write_Signed (Path : String; Payload, Trailer : SPARKNaCl.Byte_Seq) is
      F : Ada.Streams.Stream_IO.File_Type;
   begin
      Ada.Streams.Stream_IO.Create (F, Ada.Streams.Stream_IO.Out_File, Path);
      declare
         P_Raw : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Payload'Length))
           with Import, Address => Payload'Address;
         T_Raw : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Trailer'Length))
           with Import, Address => Trailer'Address;
      begin
         Ada.Streams.Stream_IO.Write (F, P_Raw);
         Ada.Streams.Stream_IO.Write (F, T_Raw);
      end;
      Ada.Streams.Stream_IO.Close (F);
   exception
      when others =>
         if Ada.Streams.Stream_IO.Is_Open (F) then
            Ada.Streams.Stream_IO.Close (F);
         end if;
         raise Signing_Unavailable with "cannot write signed output " & Path;
   end Write_Signed;

   procedure Sign (Directory, Input, Output : String) is
      pragma Unreferenced (Directory);
      Secrets_Name : Interfaces.C.Strings.chars_ptr := Interfaces.C.Strings.New_String ("secrets");
      Secrets_EP   : constant Unsigned_64 := c_startup_endpoint (Secrets_Name);
      Self_Proc    : constant Unsigned_64 := c_startup_self_process;
      Payload      : Bytes_Access := null;
      Mem_Handle   : Unsigned_64 := 0;
      Mapped_Addr  : Unsigned_64 := 0;
      Ignore       : Unsigned_64;

      procedure Cleanup is
         Rev_Msg : aliased Kernel_Message :=
           (Label => Mem_Revoke_Label, Length => Mem_Revoke_Words, others => <>);
      begin
         if Mem_Handle /= 0 then
            Ignore := c_kernel_call (Call_Endpoint_Syscall, Mem_Handle, Addr_Word (Rev_Msg'Address), 0, Forever_Deadline);
            Ignore := c_kernel_call (Close_Handle_Syscall, Mem_Handle);
            Mem_Handle := 0;
         end if;
         if Payload /= null then
            Free (Payload);
         end if;
      end Cleanup;
   begin
      Interfaces.C.Strings.Free (Secrets_Name);
      if Secrets_EP = 0 then
         raise Signing_Unavailable with
           "secrets.svc endpoint not granted to ccl-build.app (SIGN-001 slice 5)";
      end if;
      if Self_Proc = 0 then
         raise Signing_Unavailable with "self-process handle unavailable for IPC memory loan";
      end if;

      Payload := Read_All (Input);
      declare
         E : constant SA.Envelopes.Envelope := SA.Envelopes.Parse (Payload.all);
      begin
         if E.Status /= SA.Envelopes.Unsigned then
            Cleanup;
            raise Signing_Unavailable with Input & " already carries a signature or damaged envelope";
         end if;
      end;

      --  1. Create & map a 1-page memory object for the digest request / trailer reply.
      declare
         Msg : aliased Kernel_Message :=
           (Label  => Mem_Create_Label,
            Length => Mem_Create_Words,
            Words  => [1, Mem_Right_Read + Mem_Right_Write + Mem_Right_Grant, 0, 0],
            others => <>);
         Tag : Unsigned_64;
      begin
         Tag := c_kernel_call (Call_Endpoint_Syscall, Self_Proc, Addr_Word (Msg'Address), 0, Forever_Deadline);
         if Tag = 0 or else Tag = Syscall_Failed or else Msg.Length /= Mem_Reply_Words
           or else Msg.Words (0) /= Mem_Outcome_Done
         then
            Cleanup;
            raise Signing_Unavailable with "failed to allocate IPC page for secrets.svc";
         end if;
         Mem_Handle := Msg.Words (1);

         Msg := (Label => Mem_Map_Label, Length => Mem_Map_Words,
                 Words => [Mem_Map_Read_Write, 0, 0, 0], others => <>);
         Tag := c_kernel_call (Call_Endpoint_Syscall, Mem_Handle, Addr_Word (Msg'Address), 0, Forever_Deadline);
         if Tag = 0 or else Tag = Syscall_Failed or else Msg.Length /= Mem_Reply_Words
           or else Msg.Words (0) /= Mem_Outcome_Done or else Msg.Words (1) = 0
         then
            Cleanup;
            raise Signing_Unavailable with "failed to map IPC page for secrets.svc";
         end if;
         Mapped_Addr := Msg.Words (1);
      end;

      --  2. Query secrets.svc for the active builder key's signature suite &
      --     digest algorithm metadata (crypto agility; no silent downgrade).
      declare
         Page : SPARKNaCl.Byte_Seq (0 .. S_P.Builder_Page_Bytes - 1)
           with Import, Address => System'To_Address (Mapped_Addr);
         Meta_Req : aliased Kernel_Message :=
           (Label  => S_P.Get_Builder_Certs_Operation,
            Length => 4,
            Words  => [0, 0, 0, 0],
            others => <>);
         Xfer : aliased Transfer_List_Buf := [others => 0];
         Tag  : Unsigned_64;
         Lbl  : Unsigned_32;
         Active_Suite  : Unsigned_64;
         Active_Digest : Unsigned_64;
      begin
         Xfer (0) := 1;
         Xfer (1) := 0;
         Xfer (7) := Mem_Handle;
         Xfer (8) := Cap_Right_Read + Cap_Right_Write;
         Xfer (9) := Cap_Copy_Handle;

         Tag := c_kernel_call
           (Call_Endpoint_Syscall, Secrets_EP, Addr_Word (Meta_Req'Address),
            Addr_Word (Xfer'Address), Forever_Deadline);
         Lbl := Unsigned_32 (Tag and 16#FFFF_FFFF#);
         if Tag = 0 or else Tag = Syscall_Failed or else Lbl /= S_P.Reply_OK
           or else Meta_Req.Length < 4
         then
            Cleanup;
            raise Signing_Unavailable with
              "secrets.svc has no active builder key or refused metadata query (label" &
              Unsigned_32'Image (Lbl) & ")";
         end if;
         Active_Suite := Meta_Req.Words (2);
         Active_Digest := Meta_Req.Words (3);
         if Active_Suite /= Unsigned_64 (S_P.Signature_Suite'Enum_Rep (S_P.ECDSA_P384_SHA384))
           or else Active_Digest /= Unsigned_64 (S_P.Digest_Algorithm'Enum_Rep (S_P.SHA_384))
         then
            Cleanup;
            raise Signing_Unavailable with
              "unsupported builder signature suite/digest (" &
              Unsigned_64'Image (Active_Suite) & " /" & Unsigned_64'Image (Active_Digest) & ")";
         end if;

         --  3. Hash payload locally with the negotiated digest algorithm and
         --     send Sign_Program_Operation pinned to (Active_Suite, Active_Digest).
         declare
            Digest : constant SA.Digest := SPARKTLSCrypto.Hashing.SHA384.Hash (Payload.all);
            Now_Sec : constant Interfaces.C.long := c_time (System.Null_Address);
            UTC_Val : constant Unsigned_64 := (if Now_Sec > 0 then Unsigned_64 (Now_Sec) else 0);
            Req : aliased Kernel_Message :=
              (Label  => S_P.Sign_Program_Operation,
               Length => 4,
               Words  => [Active_Suite, Active_Digest, 1, Unsigned_64 (Payload.all'Length)],
               others => <>);
         begin
            Page := [others => 0];
            Page (0 .. SA.Digest_Length - 1) := Digest;
            for K in 0 .. 7 loop
               Page (SPARKNaCl.N32 (S_P.Sign_Timestamp_Offset) + SPARKNaCl.N32 (K)) :=
                 Unsigned_8 (Shift_Right (UTC_Val, K * 8) and 16#FF#);
            end loop;

            Xfer := [others => 0];
            Xfer (0) := 1;
            Xfer (1) := 0;
            Xfer (7) := Mem_Handle;
            Xfer (8) := Cap_Right_Read + Cap_Right_Write;
            Xfer (9) := Cap_Copy_Handle;

            Tag := c_kernel_call
              (Call_Endpoint_Syscall, Secrets_EP, Addr_Word (Req'Address),
               Addr_Word (Xfer'Address), Forever_Deadline);
            Lbl := Unsigned_32 (Tag and 16#FFFF_FFFF#);
            if Tag = 0 or else Tag = Syscall_Failed or else Lbl /= S_P.Reply_OK then
               declare
                  Code : constant Unsigned_64 := (if Lbl = S_P.Reply_Error then Req.Words (0) else 0);
               begin
                  Cleanup;
                  raise Signing_Unavailable with
                    "secrets.svc refused signing (reply label" & Unsigned_32'Image (Lbl) &
                    ", code" & Unsigned_64'Image (Code) & ")";
               end;
            end if;

            if Req.Length < 3 or else Req.Words (1) /= Active_Suite or else Req.Words (2) /= Active_Digest then
               Cleanup;
               raise Signing_Unavailable with "secrets.svc reply suite/digest mismatch";
            end if;

            declare
               Trailer_Len : constant Unsigned_64 := Req.Words (0);
            begin
               if Trailer_Len < Unsigned_64 (SA.Min_Envelope_Length + SA.Footer_Length)
                 or else Trailer_Len > Unsigned_64 (S_P.Builder_Page_Bytes)
               then
                  Cleanup;
                  raise Signing_Unavailable with "secrets.svc returned invalid trailer length";
               end if;
               Write_Signed (Output, Payload.all, Page (0 .. SPARKNaCl.N32 (Trailer_Len) - 1));
            end;
         end;
      end;

      Cleanup;
   exception
      when Signing_Unavailable =>
         Cleanup;
         raise;
   end Sign;

end Build_Signing;
