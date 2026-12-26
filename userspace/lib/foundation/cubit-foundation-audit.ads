------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted manifest-to-server authorization and contract matrix audit
--  (FOUND-001.5).
--
--  @description
--  Analogous to CuBit.UI.Test_Audit.Layout_Healthy: runs in < 1 s on Linux
--  against real manifest.ccl files, real CCL.Service_Roles, real Domain_Policy
--  Trust Domain envelopes, real CuBit.Foundation.Authority_Policy, and real
--  per-service Operation_Contract tables. Fails immediately on any manifest,
--  Trust Domain, authority-badge, or Loan_Access mismatch before flashing.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Foundation.Audit is

   type Audit_Report is record
      Checks_Run    : Natural := 0;
      Checks_Failed : Natural := 0;
   end record;

   function Healthy (R : Audit_Report) return Boolean is
     (R.Checks_Run > 0 and then R.Checks_Failed = 0);

   --  Run the full Foundation authorization, contract, and real-manifest
   --  matrix audit against the repository rooted at Repo_Root.
   procedure Run_All
     (Repo_Root : String;
      Report    : out Audit_Report);

end CuBit.Foundation.Audit;
