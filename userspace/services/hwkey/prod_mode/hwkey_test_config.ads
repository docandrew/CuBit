------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Production hwkey.svc build configuration (SEC-027.5): test-only mock PIV
--  token and caller-supplied TOTP timestamps are compiled OUT.
------------------------------------------------------------------------------
package HWKey_Test_Config is
   Allow_Test_Mock : constant Boolean := False;
end HWKey_Test_Config;
