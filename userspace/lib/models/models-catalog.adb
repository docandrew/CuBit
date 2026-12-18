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

   function Catalog_Summary return String is
     ("catalog[6]: " &
      "1)ada.linear.spam-f32[1M,F32] " &
      "2)ada.transformer.spam-q8[4M,Q8_0] " &
      "3)ada.transformer.spam-q4-shld[2M,Q4_0,shld] " &
      "4)smollm2-135m-q8_0[138M,Q8_0,pin=5a139571] " &
      "5)qwen2.5-1.5b-q4_k_m[1066M,Q4_K_M,pin=6a1a2eb6] " &
      "6)cloud.llm-flagship[Remote_Cloud,llm.svc]");

end Models.Catalog;
