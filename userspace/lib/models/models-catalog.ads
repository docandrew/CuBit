-------------------------------------------------------------------------------
--  CuBit Models Library — Pinned Curated Model Catalog (SPARK-Proved)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pinned SHA-256 catalog entries matching userspace/services/models/models-catalog.ccl.
--  Allows models.svc to verify loaded GGUFs against curated SHA-256 digests and
--  advertise vetted models + COMP-001 interface compatibility (com.cubit-os.model.*@1).
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.Catalog with
   SPARK_Mode => On,
   Pure
is
   type Pin_Check_Result is (Pin_Verified, Pin_Mismatch, Pin_Uncataloged);

   type Entry_Index is range 1 .. 6;

   --  Verify a loaded GGUF filename (either "smollm2-135m-q8_0.gguf" or
   --  "@system/models/smollm2-135m-q8_0.gguf") against its pinned SHA-256.
   function Verify_GGUF_Pin
     (Path_Or_File : String;
      Actual       : Digest_256) return Pin_Check_Result;

   --  Concise single-line catalog summary for CCL.IPC `models.catalog`.
   function Catalog_Summary return String;

   --  Canonical COMP-001 interface names for built-in typed model slots.
   Slot_Email_Spam_Contract : constant String := "com.cubit-os.model.email-spam-classifier@1";
   Slot_Summarize_Contract  : constant String := "com.cubit-os.model.text-summarizer@1";
   Slot_Generate_Contract   : constant String := "com.cubit-os.model.generate@1";

   function Is_Spam_Slot_Name (Name : String) return Boolean is
     (Name = "mail.spam_triage" or else Name = Slot_Email_Spam_Contract);

   function Is_Summarize_Slot_Name (Name : String) return Boolean is
     (Name = "text.summarize" or else Name = Slot_Summarize_Contract);

end Models.Catalog;
