------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Headless KVM test-only hwkey.svc configuration (SEC-027.5): enables
--  System_Domain-gated Op_Test_Control mock PIV token for domain-ceilings.
------------------------------------------------------------------------------
package HWKey_Test_Config is
   Allow_Test_Mock : constant Boolean := True;
end HWKey_Test_Config;
