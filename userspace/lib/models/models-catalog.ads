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
with Models.Adapter;
with Models.Policy;

package Models.Catalog with
   SPARK_Mode => On,
   Pure
is
   type Pin_Check_Result is (Pin_Verified, Pin_Mismatch, Pin_Uncataloged);

   type Entry_Index is range 1 .. 9;
   type Downloaded_Map is array (Entry_Index) of Boolean;

   --  Authoritative catalog metadata (single source of truth for models.svc
   --  and models.app Nutrition Facts / Library spreadsheet).
   function Entry_Id           (Idx : Entry_Index) return String;
   function Entry_Display_Name (Idx : Entry_Index) return String;
   function Entry_Publisher    (Idx : Entry_Index) return String;
   function Entry_Release_Date (Idx : Entry_Index) return String;
   function Entry_License      (Idx : Entry_Index) return String;
   function Entry_Tasks        (Idx : Entry_Index) return String;
   function Entry_Primary_Task (Idx : Entry_Index) return String;
   function Entry_Summary      (Idx : Entry_Index) return String;
   function Entry_Quant        (Idx : Entry_Index) return String;
   function Entry_Pin          (Idx : Entry_Index) return String;
   function Entry_Mode         (Idx : Entry_Index) return Models.Adapter.Binding_Mode;
   function Entry_Locality     (Idx : Entry_Index) return Models.Policy.Locality;
   function Entry_Size_MiB     (Idx : Entry_Index) return Natural;
   function Entry_Ram_MiB      (Idx : Entry_Index) return Natural;
   function Entry_Is_Builtin   (Idx : Entry_Index) return Boolean;
   function Entry_Is_GGUF      (Idx : Entry_Index) return Boolean;
   function Entry_Download_Host (Idx : Entry_Index) return String;
   function Entry_Download_Path (Idx : Entry_Index) return String;

   --  Look up a curated GGUF catalog entry by exact filename, lowercase alias,
   --  or short ID (e.g. "qwen3-4b", "inkling-2-mini"). Rejects uncataloged names.
   procedure Find_GGUF_Entry
     (Query : String;
      Found : out Boolean;
      Idx   : out Entry_Index)
   with Post => (if Found then Entry_Is_GGUF (Idx));

   --  SPARK-proved HTTPS redirect host allowlist for models-fetch.app:
   --  permits ONLY huggingface.co, *.huggingface.co, and *.hf.co.
   function Is_Allowed_Redirect_Host (Host : String) return Boolean;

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
