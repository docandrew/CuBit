-------------------------------------------------------------------------------
--  CuBit Models Library — Pinned Curated Model Catalog
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Models.Catalog with
   SPARK_Mode => On
is
   --  Pinned SHA-256 of SmolLM2-135M-Instruct-Q8_0.gguf:
   --    5a1395716f7913741cc51d98581b9b1228d80987a9f7d3664106742eb06bba83
   SmolLM2_135M_Q8_Digest : constant Digest_256 :=
     [16#5A#, 16#13#, 16#95#, 16#71#, 16#6F#, 16#79#, 16#13#, 16#74#,
      16#1C#, 16#C5#, 16#1D#, 16#98#, 16#58#, 16#1B#, 16#9B#, 16#12#,
      16#28#, 16#D8#, 16#09#, 16#87#, 16#A9#, 16#F7#, 16#D3#, 16#66#,
      16#41#, 16#06#, 16#74#, 16#2E#, 16#B0#, 16#6B#, 16#BA#, 16#83#];

   --  Pinned SHA-256 of qwen2.5-1.5b-instruct-q4_k_m.gguf:
   --    6a1a2eb6d15622bf3c96857206351ba97e1af16c30d7a74ee38970e434e9407e
   Qwen25_15B_Q4K_Digest : constant Digest_256 :=
     [16#6A#, 16#1A#, 16#2E#, 16#B6#, 16#D1#, 16#56#, 16#22#, 16#BF#,
      16#3C#, 16#96#, 16#85#, 16#72#, 16#06#, 16#35#, 16#1B#, 16#A9#,
      16#7E#, 16#1A#, 16#F1#, 16#6C#, 16#30#, 16#D7#, 16#A7#, 16#4E#,
      16#E3#, 16#89#, 16#70#, 16#E4#, 16#34#, 16#E9#, 16#40#, 16#7E#];

   function Basename_Matches (Path : String; Name : String) return Boolean
   with Pre => Name'Length > 0
   is
   begin
      if Path'Length = Name'Length then
         return Path = Name;
      elsif Path'Length > Name'Length then
         declare
            Cut : constant Integer := Path'Last - Name'Length;
         begin
            return Path (Cut) = '/'
              and then Path (Cut + 1 .. Path'Last) = Name;
         end;
      else
         return False;
      end if;
   end Basename_Matches;

   function Verify_GGUF_Pin
     (Path_Or_File : String;
      Actual       : Digest_256) return Pin_Check_Result
   is
   begin
      if Basename_Matches (Path_Or_File, "smollm2-135m-q8_0.gguf")
        or else Basename_Matches (Path_Or_File, "SmolLM2-135M-Instruct-Q8_0.gguf")
      then
         return (if Actual = SmolLM2_135M_Q8_Digest then Pin_Verified else Pin_Mismatch);
      elsif Basename_Matches (Path_Or_File, "qwen2.5-1.5b-instruct-q4_k_m.gguf") then
         return (if Actual = Qwen25_15B_Q4K_Digest then Pin_Verified else Pin_Mismatch);
      else
         return Pin_Uncataloged;
      end if;
   end Verify_GGUF_Pin;

   function Entry_Id (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "smollm2-135m-q8_0.gguf",
         when 2 => "qwen2.5-1.5b-instruct-q4_k_m.gguf",
         when 3 => "ada.transformer.spam-q8",
         when 4 => "ada.linear.spam-f32",
         when 5 => "ada.transformer.spam-q4-shld",
         when 6 => "cloud.llm-flagship");

   function Entry_Display_Name (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "SmolLM2 135M",
         when 2 => "Qwen 2.5 1.5B",
         when 3 => "Built-in Fast Filter",
         when 4 => "Built-in Classic Filter",
         when 5 => "Built-in Shielded Filter",
         when 6 => "Cloud Assistant");

   function Entry_Publisher (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "HuggingFaceTB",
         when 2 => "Qwen Team (Alibaba)",
         when 3 | 4 | 5 => "CuBit Project",
         when 6 => "External Provider");

   function Entry_Release_Date (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "2024-11-01",
         when 2 => "2024-09-19",
         when 3 | 4 | 5 => "2026-12-19",
         when 6 => "Managed");

   function Entry_License (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 => "Apache-2.0",
         when 3 | 4 | 5 => "GPL-3.0-or-later",
         when 6 => "Provider Terms");

   function Entry_Tasks (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 => "Summaries, Email Priority, Assistant",
         when 3 | 4 | 5 => "Spam Filter",
         when 6 => "Spam Filter, Summaries, Assistant");

   function Entry_Primary_Task (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 => "Language Model",
         when 3 | 4 | 5 => "Spam Filter",
         when 6 => "Cloud API");

   function Entry_Summary (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "Compact on-device language model for summaries, triage, and quick Q&A.",
         when 2 => "Higher-accuracy local language model for writing, summaries, and email triage.",
         when 3 => "Tiny on-device neural spam classifier included with CuBit. Instant response.",
         when 4 => "Lightweight classical linear spam classifier with minimal memory use.",
         when 5 => "Zero-trace spam classifier that wipes working memory after every message.",
         when 6 => "Remote AI provider using your API key in Secrets. Blocked in Shielded zones.");

   function Entry_Quant (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "Q8_0",
         when 2 => "Q4_K_M",
         when 3 => "Q8_0 (Ada)",
         when 4 => "F32 (Classical ML)",
         when 5 => "Q4_0 (Zero-Trace)",
         when 6 => "Remote API");

   function Entry_Pin (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "5a1395716f791374",
         when 2 => "6a1a2eb6d15622bf",
         when 3 | 4 | 5 => "built-in-signed",
         when 6 => "tls-1.3");

   function Entry_Mode (Idx : Entry_Index) return Models.Adapter.Binding_Mode is
     (case Idx is
         when 3 | 4 | 5 => Models.Adapter.Direct_Native,
         when 1 | 2 | 6 => Models.Adapter.LLM_Adapted);

   function Entry_Locality (Idx : Entry_Index) return Models.Policy.Locality is
     (case Idx is
         when 5 => Models.Policy.Local_Shielded,
         when 6 => Models.Policy.Remote_Cloud,
         when others => Models.Policy.Local_Standard);

   function Entry_Size_MiB (Idx : Entry_Index) return Natural is
     (case Idx is
         when 1 => 138,
         when 2 => 1066,
         when others => 0);

   function Entry_Ram_MiB (Idx : Entry_Index) return Natural is
     (case Idx is
         when 1 => 320,
         when 2 => 1536,
         when 3 => 4,
         when 4 => 1,
         when 5 => 2,
         when 6 => 0);

   function Entry_Is_Builtin (Idx : Entry_Index) return Boolean is
     (Idx in 3 | 4 | 5);

   function Entry_Is_GGUF (Idx : Entry_Index) return Boolean is
     (Idx in 1 | 2);

   function Catalog_Summary return String is
     ("catalog[6]: " &
      "1)ada.linear.spam-f32[1M,F32] " &
      "2)ada.transformer.spam-q8[4M,Q8_0] " &
      "3)ada.transformer.spam-q4-shld[2M,Q4_0,shld] " &
      "4)smollm2-135m-q8_0[138M,Q8_0,pin=5a139571] " &
      "5)qwen2.5-1.5b-q4_k_m[1066M,Q4_K_M,pin=6a1a2eb6] " &
      "6)cloud.llm-flagship[Remote_Cloud,llm.svc]");

end Models.Catalog;
