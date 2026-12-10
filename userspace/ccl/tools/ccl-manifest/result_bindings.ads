------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The typed process result binding of one program: package Process_Result,
--  generated with Startup and Parameters from its manifest's canonical result
--  signature (result => (Result_Signature.Declared "...")).
--
--  @description
--  Process_Result declares the result type and every type it reaches as Ada
--  types (Type_Codecs), the signature's SHA-256 Identity, To_Text, a total
--  canonical Encode (SPARK), Publish (writes to the launcher-owned result
--  page via CuBit.Process_Results), and Return_Value (Publish + clean exit).
--
--  A manifest that declares no result gets an empty Pure Process_Result
--  package.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Strings.Unbounded;
with CuBit.Result_Signatures;

package Result_Bindings is
   --  Spec_Path names process_result.ads; the body goes beside it. Program is
   --  the manifest's identity. Root_Name and Signature are empty when the
   --  manifest declares no typed result.
   procedure Emit
     (Spec_Path, Program, Root_Name, Signature : String;
      Digest : CuBit.Result_Signatures.Identity;
      Success : out Boolean; Detail : out Ada.Strings.Unbounded.Unbounded_String);
end Result_Bindings;
