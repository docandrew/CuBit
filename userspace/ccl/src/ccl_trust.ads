------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Platform backend for trust.* (CCL.Interfaces.Trust).
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Interfaces.Trust;
with CuBit.Failures;

package CCL_Trust is
   function Available return Boolean;

   procedure Query_Kernel
     (Chain : out CCL.Interfaces.Trust.Trust_Chain_Record;
      OK    : out Boolean;
      Why   : out CuBit.Failures.Failure);

   procedure Query_Target
     (Target : String;
      Chain  : out CCL.Interfaces.Trust.Trust_Chain_Record;
      OK     : out Boolean;
      Why    : out CuBit.Failures.Failure);

   procedure List_Signers
     (Entries : out CCL.Interfaces.Trust.Trusted_Signer_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Query_Signer
     (ID   : String;
      Info : out CCL.Interfaces.Trust.Trusted_Signer_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure);

end CCL_Trust;
