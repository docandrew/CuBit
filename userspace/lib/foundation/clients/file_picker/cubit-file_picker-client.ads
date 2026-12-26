------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for file-picker.app ("Powerbox").
--
--  @description
--  Uses CuBit.Foundation.Contracts.File_Picker for loan access and sizing,
--  CuBit.File_Picker_Codec for request/reply serialization, enforces
--  Revoke_Peers after every call, and preserves every distinct protocol
--  outcome (Picked_Path, Picked_Folder, Picked_Paths, Picked_Snapshot,
--  Cancelled, Denied, Busy, Timed_Out, Service_Unavailable, etc.).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.File_Picker_Codec;
with CuBit.File_Picker_Protocol;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.File_Picker;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;

package CuBit.File_Picker.Client is

   package F   renames CuBit.Foundation;
   package CFP renames CuBit.Foundation.Contracts.File_Picker;
   package FPC renames CuBit.File_Picker_Codec;
   package FPP renames CuBit.File_Picker_Protocol;
   package H   renames CuBit.Handles;
   package MO  renames CuBit.Handles.Memory_Objects;

   Interactive_Deadline_Ms : constant F.Milliseconds := 600_000; -- 10 minutes
   Cancel_Deadline_Ms      : constant F.Milliseconds := 2_000;

   type Outcome_Kind is
     (Picked_Path,
      Picked_Folder,
      Picked_Paths,
      Picked_Snapshot,
      Cancelled,
      Denied,
      Busy,
      Timed_Out,
      Loan_Failed,
      Service_Unavailable,
      Call_Ended,
      Call_Revoked,
      Malformed_Reply,
      Protocol_Refused);

   type Pick_Result is record
      Outcome       : Outcome_Kind := Service_Unavailable;
      Path          : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
      Path_Len      : Natural range 0 .. FPP.Max_Path_Bytes := 0;
      Is_Writable   : Boolean := False;
      Multi_Count   : Natural := 0;
      Multi_Bytes   : Natural := 0;
      Snapshot_Mem  : MO.Memory := MO.No_Memory;
      Snapshot_Size : Unsigned_64 := 0;
      Deny_Reason   : Unsigned_64 := 0;
   end record;

   function Describe (Kind : Outcome_Kind) return String;

   --  Invoke the Powerbox with a caller-supplied mapped RW loan buffer
   --  (at least FPP.Loan_Bytes; FPP.Interactive_Loan_Bytes recommended for
   --  multi-file picks). For Outcome = Picked_Paths, the caller decodes the
   --  "FPL1" list directly from Loan.Base (1 .. Result.Multi_Bytes) via
   --  CuBit.File_Picker_Codec.Check_Multi_Paths / Next_Multi_Path before
   --  reusing Loan. For Outcome = Picked_Snapshot, the caller owns
   --  Result.Snapshot_Mem and must close it with MO.Close.
   procedure Pick
     (Target      : H.Endpoint;
      Flags       : FPP.Pick_Flags;
      Desc        : FPC.Pick_Descriptor;
      Loan        : CuBit.Memory_Loans.Buffer;
      Result      : out Pick_Result;
      Deadline_Ms : F.Milliseconds := Interactive_Deadline_Ms);

   --  Request cancellation of an in-flight interactive pick owned by this
   --  process (safe to call from another thread when closing the app window).
   procedure Cancel
     (Target      : H.Endpoint;
      Deadline_Ms : F.Milliseconds := Cancel_Deadline_Ms);

end CuBit.File_Picker.Client;
