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

   --  Pinned SHA-256 of qwen2.5-3b-instruct-q4_k_m.gguf:
   --    626b4a6678b86442240e33df819e00132d3ba7dddfe1cdc4fbb18e0a9615c62d
   Qwen25_3B_Q4K_Digest : constant Digest_256 :=
     [16#62#, 16#6B#, 16#4A#, 16#66#, 16#78#, 16#B8#, 16#64#, 16#42#,
      16#24#, 16#0E#, 16#33#, 16#DF#, 16#81#, 16#9E#, 16#00#, 16#13#,
      16#2D#, 16#3B#, 16#A7#, 16#DD#, 16#DF#, 16#E1#, 16#CD#, 16#C4#,
      16#FB#, 16#B1#, 16#8E#, 16#0A#, 16#96#, 16#15#, 16#C6#, 16#2D#];

   --  Pinned SHA-256 of Qwen3-4B-Q4_K_M.gguf:
   --    7485fe6f11af29433bc51cab58009521f205840f5b4ae3a32fa7f92e8534fdf5
   Qwen3_4B_Q4K_Digest : constant Digest_256 :=
     [16#74#, 16#85#, 16#FE#, 16#6F#, 16#11#, 16#AF#, 16#29#, 16#43#,
      16#3B#, 16#C5#, 16#1C#, 16#AB#, 16#58#, 16#00#, 16#95#, 16#21#,
      16#F2#, 16#05#, 16#84#, 16#0F#, 16#5B#, 16#4A#, 16#E3#, 16#A3#,
      16#2F#, 16#A7#, 16#F9#, 16#2E#, 16#85#, 16#34#, 16#FD#, 16#F5#];

   --  Pinned SHA-256 of Inkling-2-Mini-Q4_K_M.gguf:
   --    dac3702abcb5684cbcb1fbd148d94b2d531283be974630ac61964d194db483de
   Inkling2_Mini_Q4K_Digest : constant Digest_256 :=
     [16#DA#, 16#C3#, 16#70#, 16#2A#, 16#BC#, 16#B5#, 16#68#, 16#4C#,
      16#BC#, 16#B1#, 16#FB#, 16#D1#, 16#48#, 16#D9#, 16#4B#, 16#2D#,
      16#53#, 16#12#, 16#83#, 16#BE#, 16#97#, 16#46#, 16#30#, 16#AC#,
      16#61#, 16#96#, 16#4D#, 16#19#, 16#4D#, 16#B4#, 16#83#, 16#DE#];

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
      elsif Basename_Matches (Path_Or_File, "qwen2.5-3b-instruct-q4_k_m.gguf") then
         return (if Actual = Qwen25_3B_Q4K_Digest then Pin_Verified else Pin_Mismatch);
      elsif Basename_Matches (Path_Or_File, "Qwen3-4B-Q4_K_M.gguf")
        or else Basename_Matches (Path_Or_File, "qwen3-4b-q4_k_m.gguf")
      then
         return (if Actual = Qwen3_4B_Q4K_Digest then Pin_Verified else Pin_Mismatch);
      elsif Basename_Matches (Path_Or_File, "Inkling-2-Mini-Q4_K_M.gguf")
        or else Basename_Matches (Path_Or_File, "inkling-2-mini-q4_k_m.gguf")
      then
         return (if Actual = Inkling2_Mini_Q4K_Digest then Pin_Verified else Pin_Mismatch);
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
         when 6 => "cloud.llm-flagship",
         when 7 => "qwen2.5-3b-instruct-q4_k_m.gguf",
         when 8 => "Qwen3-4B-Q4_K_M.gguf",
         when 9 => "Inkling-2-Mini-Q4_K_M.gguf");

   function Entry_Display_Name (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "SmolLM2 135M",
         when 2 => "Qwen 2.5 1.5B",
         when 3 => "Built-in Fast Filter",
         when 4 => "Built-in Classic Filter",
         when 5 => "Built-in Shielded Filter",
         when 6 => "Cloud Assistant",
         when 7 => "Qwen 2.5 3B",
         when 8 => "Qwen 3 4B",
         when 9 => "Inkling 2 Mini 26B MoE");

   function Entry_Publisher (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "HuggingFaceTB",
         when 2 | 7 | 8 => "Qwen Team (Alibaba)",
         when 3 | 4 | 5 => "CuBit Project",
         when 6 => "External Provider",
         when 9 => "Inkling AI");

   function Entry_Release_Date (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "2024-11-01",
         when 2 | 7 => "2024-09-19",
         when 3 | 4 | 5 => "2026-12-19",
         when 6 => "Managed",
         when 8 => "2025-04-29",
         when 9 => "2026-03-01");

   function Entry_License (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 | 7 | 8 | 9 => "Apache-2.0",
         when 3 | 4 | 5 => "GPL-3.0-or-later",
         when 6 => "Provider Terms");

   function Entry_Tasks (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 | 7 | 8 | 9 => "Summaries, Email Priority, Assistant",
         when 3 | 4 | 5 => "Spam Filter",
         when 6 => "Spam Filter, Summaries, Assistant");

   function Entry_Primary_Task (Idx : Entry_Index) return String is
     (case Idx is
         when 1 | 2 | 7 | 8 | 9 => "Language Model",
         when 3 | 4 | 5 => "Spam Filter",
         when 6 => "Cloud API");

   function Entry_Summary (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "Compact on-device language model for summaries, triage, and quick Q&A.",
         when 2 => "Higher-accuracy local language model for writing, summaries, and email triage.",
         when 3 => "Tiny on-device neural spam classifier included with CuBit. Instant response.",
         when 4 => "Lightweight classical linear spam classifier with minimal memory use.",
         when 5 => "Zero-trace spam classifier that wipes working memory after every message.",
         when 6 => "Remote AI provider using your API key in Secrets. Blocked in Shielded zones.",
         when 7 => "3B instruction model with strong reasoning and fast Q4_K_M inference.",
         when 8 => "4B Qwen3 dense model with per-head QK-RMSNorm for coding and writing.",
         when 9 => "26.4B sparse MoE (3.4B active, 128 experts, 48 looped layers) for local flagship quality.");

   function Entry_Quant (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "Q8_0",
         when 2 | 7 | 8 => "Q4_K_M",
         when 3 => "Q8_0 (Ada)",
         when 4 => "F32 (Classical ML)",
         when 5 => "Q4_0 (Zero-Trace)",
         when 6 => "Remote API",
         when 9 => "Q4_K_M (MoE 26B/3.4B)");

   function Entry_Pin (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "5a1395716f791374",
         when 2 => "6a1a2eb6d15622bf",
         when 3 | 4 | 5 => "built-in-signed",
         when 6 => "tls-1.3",
         when 7 => "626b4a6678b86442",
         when 8 => "7485fe6f11af2943",
         when 9 => "dac3702abcb5684c");

   function Entry_Mode (Idx : Entry_Index) return Models.Adapter.Binding_Mode is
     (case Idx is
         when 3 | 4 | 5 => Models.Adapter.Direct_Native,
         when 1 | 2 | 6 | 7 | 8 | 9 => Models.Adapter.LLM_Adapted);

   function Entry_Locality (Idx : Entry_Index) return Models.Policy.Locality is
     (case Idx is
         when 5 => Models.Policy.Local_Shielded,
         when 6 => Models.Policy.Remote_Cloud,
         when others => Models.Policy.Local_Standard);

   function Entry_Size_MiB (Idx : Entry_Index) return Natural is
     (case Idx is
         when 1 => 138,
         when 2 => 1066,
         when 7 => 2008,
         when 8 => 2382,
         when 9 => 16660,
         when others => 0);

   function Entry_Ram_MiB (Idx : Entry_Index) return Natural is
     (case Idx is
         when 1 => 320,
         when 2 => 1536,
         when 3 => 4,
         when 4 => 1,
         when 5 => 2,
         when 6 => 0,
         when 7 => 2816,
         when 8 => 3584,
         when 9 => 18432);

   function Entry_Is_Builtin (Idx : Entry_Index) return Boolean is
     (Idx in 3 | 4 | 5);

   function Entry_Is_GGUF (Idx : Entry_Index) return Boolean is
     (Idx in 1 | 2 | 7 | 8 | 9);

   function Entry_Download_Host (Idx : Entry_Index) return String is
     (if Entry_Is_GGUF (Idx) then "huggingface.co" else "");

   function Entry_Download_Path (Idx : Entry_Index) return String is
     (case Idx is
         when 1 => "/bartowski/SmolLM2-135M-Instruct-GGUF/resolve/main/SmolLM2-135M-Instruct-Q8_0.gguf",
         when 2 => "/Qwen/Qwen2.5-1.5B-Instruct-GGUF/resolve/main/qwen2.5-1.5b-instruct-q4_k_m.gguf",
         when 7 => "/Qwen/Qwen2.5-3B-Instruct-GGUF/resolve/main/qwen2.5-3b-instruct-q4_k_m.gguf",
         when 8 => "/Qwen/Qwen3-4B-GGUF/resolve/main/Qwen3-4B-Q4_K_M.gguf",
         when 9 => "/unsloth/Inkling-2-Mini-GGUF/resolve/main/Inkling-2-Mini-Q4_K_M.gguf",
         when others => "");

   procedure Find_GGUF_Entry
     (Query : String;
      Found : out Boolean;
      Idx   : out Entry_Index)
   is
   begin
      Found := True;
      if Query = "smollm2-135m-q8_0.gguf"
        or else Query = "SmolLM2-135M-Instruct-Q8_0.gguf"
        or else Query = "smollm2-135m-q8_0"
        or else Query = "smollm2-135m"
        or else Query = "smollm2"
      then
         Idx := 1;
      elsif Query = "qwen2.5-1.5b-instruct-q4_k_m.gguf"
        or else Query = "qwen2.5-1.5b-q4_k_m"
        or else Query = "qwen2.5-1.5b"
      then
         Idx := 2;
      elsif Query = "qwen2.5-3b-instruct-q4_k_m.gguf"
        or else Query = "qwen2.5-3b-q4_k_m"
        or else Query = "qwen2.5-3b"
      then
         Idx := 7;
      elsif Query = "Qwen3-4B-Q4_K_M.gguf"
        or else Query = "qwen3-4b-q4_k_m.gguf"
        or else Query = "qwen3-4b-q4_k_m"
        or else Query = "qwen3-4b"
      then
         Idx := 8;
      elsif Query = "Inkling-2-Mini-Q4_K_M.gguf"
        or else Query = "inkling-2-mini-q4_k_m.gguf"
        or else Query = "inkling-2-mini-q4_k_m"
        or else Query = "inkling-2-mini"
        or else Query = "inkling"
      then
         Idx := 9;
      else
         Found := False;
         Idx   := 1;
      end if;
   end Find_GGUF_Entry;

   function Has_Host_Suffix (Host : String; Suffix : String) return Boolean
   with Pre => Suffix'Length > 0 and then Host'Length <= 253
   is
   begin
      if Host'Length <= Suffix'Length then
         return False;
      end if;
      declare
         Cut : constant Integer := Host'Last - Suffix'Length;
      begin
         return Host (Cut) = '.'
           and then Host (Cut + 1 .. Host'Last) = Suffix;
      end;
   end Has_Host_Suffix;

   function Is_Allowed_Redirect_Host (Host : String) return Boolean is
   begin
      if Host'Length = 0 or else Host'Length > 253 then
         return False;
      end if;
      for I in Host'Range loop
         declare
            C : constant Character := Host (I);
         begin
            if C not in 'a' .. 'z' | '0' .. '9' | '-' | '.' then
               return False;
            end if;
            if C = '.' and then (I = Host'First or else I = Host'Last
                                 or else Host (I - 1) = '.')
            then
               return False;
            end if;
         end;
      end loop;
      return Host = "huggingface.co"
        or else Has_Host_Suffix (Host, "huggingface.co")
        or else Has_Host_Suffix (Host, "hf.co");
   end Is_Allowed_Redirect_Host;

   function Catalog_Summary return String is
     ("catalog[9]: " &
      "1)ada.linear.spam-f32[1M,F32] " &
      "2)ada.transformer.spam-q8[4M,Q8_0] " &
      "3)ada.transformer.spam-q4-shld[2M,Q4_0,shld] " &
      "4)smollm2-135m-q8_0[138M,Q8_0,pin=5a139571] " &
      "5)qwen2.5-1.5b-q4_k_m[1066M,Q4_K_M,pin=6a1a2eb6] " &
      "6)qwen2.5-3b-q4_k_m[2008M,Q4_K_M,pin=626b4a66] " &
      "7)qwen3-4b-q4_k_m[2382M,Q4_K_M,pin=7485fe6f] " &
      "8)inkling-2-mini-q4_k_m[16660M,MoE,pin=dac3702a] " &
      "9)cloud.llm-flagship[Remote_Cloud,llm.svc]");

end Models.Catalog;
