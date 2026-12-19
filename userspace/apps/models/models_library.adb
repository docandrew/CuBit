------------------------------------------------------------------------------
--  CuBit Models (models.app) — Scalable Library Catalog Model
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Models_Library is

   package MC renames Models_Client;
   use type Models.Policy.Locality;

   procedure Put (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Put;

   function Trim_Nat (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   function To_Lower (C : Character) return Character is
   begin
      if C in 'A' .. 'Z' then
         return Character'Val (Character'Pos (C) + 32);
      end if;
      return C;
   end To_Lower;

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Start + K)) /= To_Lower (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Compare_CI (A, B : String) return Integer is
      Len : constant Natural := Natural'Min (A'Length, B'Length);
   begin
      for K in 0 .. Len - 1 loop
         declare
            CA : constant Character := To_Lower (A (A'First + K));
            CB : constant Character := To_Lower (B (B'First + K));
         begin
            if CA < CB then
               return -1;
            elsif CA > CB then
               return 1;
            end if;
         end;
      end loop;
      if A'Length < B'Length then
         return -1;
      elsif A'Length > B'Length then
         return 1;
      end if;
      return 0;
   end Compare_CI;

   function Size_Text (E : Library_Item) return String is
   begin
      if E.Locality = Models.Policy.Remote_Cloud then
         return "Remote";
      elsif E.Size_MiB = 0 then
         return "Built-in";
      elsif E.Size_MiB >= 1024 then
         declare
            Whole : constant Natural := E.Size_MiB / 1024;
            Tenth : constant Natural := ((E.Size_MiB mod 1024) * 10) / 1024;
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Tenth) & " GB";
         end;
      else
         return Trim_Nat (E.Size_MiB) & " MB";
      end if;
   end Size_Text;

   procedure Append_Item
     (Items : in out Item_Array;
      Count : in out Natural;
      Item  : Library_Item)
   is
   begin
      if Count < Max_Items then
         Count := Count + 1;
         Items (Count) := Item;
      end if;
   end Append_Item;

   function Make_Item
     (Raw_Id       : String;
      Name         : String;
      Publisher    : String;
      Release_Date : String;
      License      : String;
      Tasks_Label  : String;
      Primary_Task : String;
      Summary      : String;
      Quant        : String;
      Pin          : String;
      Mode         : Models.Adapter.Binding_Mode;
      Locality     : Models.Policy.Locality;
      Size_MiB     : Natural;
      Ram_MiB      : Natural;
      Downloaded   : Boolean;
      Loaded       : Boolean;
      Loadable     : Boolean;
      Catalog_Idx  : Natural := 0) return Library_Item
   is
      E : Library_Item;
   begin
      Put (E.Raw_Id, E.Raw_Id_N, Raw_Id);
      Put (E.Name, E.Name_N, Name);
      Put (E.Publisher, E.Pub_N, Publisher);
      Put (E.Release_Date, E.Date_N, Release_Date);
      Put (E.License, E.Lic_N, License);
      Put (E.Tasks_Label, E.Tasks_N, Tasks_Label);
      Put (E.Primary_Task, E.PTask_N, Primary_Task);
      Put (E.Summary, E.Sum_N, Summary);
      Put (E.Quant, E.Quant_N, Quant);
      Put (E.Pin, E.Pin_N, Pin);
      E.Mode := Mode;
      E.Locality := Locality;
      E.Size_MiB := Size_MiB;
      E.Ram_MiB := Ram_MiB;
      E.Downloaded := Downloaded;
      E.Loaded := Loaded;
      E.Loadable := Loadable;
      E.Catalog_Idx := Catalog_Idx;
      return E;
   end Make_Item;

   procedure Build_Items
     (Catalog       : MC.Catalog_List;
      Catalog_Count : Natural;
      Ext_Loaded    : Boolean;
      Ext_Model     : String;
      Items         : out Item_Array;
      Count         : out Natural)
   is
      Has_Smol : Boolean := False;
      Has_Qwen : Boolean := False;
   begin
      Items := [others => <>];
      Count := 0;

      --  1. Catalog GGUF packages reported by models.svc
      for I in 1 .. Catalog_Count loop
         declare
            C    : MC.Catalog_Item renames Catalog (I);
            Id_S : constant String := MC.Img (C.Id);
            Q_S  : constant String := MC.Img (C.Quant);
            P_S  : constant String := MC.Img (C.Pin);
            Is_Loaded : constant Boolean := Ext_Loaded and then Ext_Model = Id_S;
         begin
            if Id_S = "smollm2-135m-q8_0.gguf" then
               Has_Smol := True;
               Append_Item
                 (Items, Count,
                  Make_Item
                    (Raw_Id       => Id_S,
                     Name         => "SmolLM2 135M",
                     Publisher    => "HuggingFaceTB",
                     Release_Date => "2024-11-01",
                     License      => "Apache-2.0",
                     Tasks_Label  => "Summaries, Email Priority, Assistant",
                     Primary_Task => "Language Model",
                     Summary      => "Compact on-device language model for summaries, triage, and quick Q&A.",
                     Quant        => (if Q_S'Length > 0 then Q_S else "Q8_0"),
                     Pin          => P_S,
                     Mode         => C.Mode,
                     Locality     => C.Locality,
                     Size_MiB     => (if C.Size_MiB > 0 then C.Size_MiB else 138),
                     Ram_MiB      => (if C.Ram_MiB > 0 then C.Ram_MiB else 320),
                     Downloaded   => True,
                     Loaded       => Is_Loaded,
                     Loadable     => True,
                     Catalog_Idx  => I));
            elsif Id_S = "qwen2.5-1.5b-instruct-q4_k_m.gguf" then
               Has_Qwen := True;
               Append_Item
                 (Items, Count,
                  Make_Item
                    (Raw_Id       => Id_S,
                     Name         => "Qwen 2.5 1.5B",
                     Publisher    => "Qwen Team (Alibaba)",
                     Release_Date => "2024-09-19",
                     License      => "Apache-2.0",
                     Tasks_Label  => "Summaries, Email Priority, Assistant",
                     Primary_Task => "Language Model",
                     Summary      => "Higher-accuracy local language model for writing, summaries, and email triage.",
                     Quant        => (if Q_S'Length > 0 then Q_S else "Q4_K_M"),
                     Pin          => P_S,
                     Mode         => C.Mode,
                     Locality     => C.Locality,
                     Size_MiB     => (if C.Size_MiB > 0 then C.Size_MiB else 1068),
                     Ram_MiB      => (if C.Ram_MiB > 0 then C.Ram_MiB else 1400),
                     Downloaded   => Is_Loaded,
                     Loaded       => Is_Loaded,
                     Loadable     => True,
                     Catalog_Idx  => I));
            elsif Id_S'Length > 5 and then Id_S (Id_S'Last - 4 .. Id_S'Last) = ".gguf" then
               Append_Item
                 (Items, Count,
                  Make_Item
                    (Raw_Id       => Id_S,
                     Name         => Id_S,
                     Publisher    => "CuBit Storehouse",
                     Release_Date => "2026-12-19",
                     License      => "Open Weights",
                     Tasks_Label  => "Summaries, Email Priority, Assistant",
                     Primary_Task => "Language Model",
                     Summary      => "Verified GGUF model package.",
                     Quant        => (if Q_S'Length > 0 then Q_S else "GGUF"),
                     Pin          => P_S,
                     Mode         => C.Mode,
                     Locality     => C.Locality,
                     Size_MiB     => C.Size_MiB,
                     Ram_MiB      => C.Ram_MiB,
                     Downloaded   => Is_Loaded,
                     Loaded       => Is_Loaded,
                     Loadable     => True,
                     Catalog_Idx  => I));
            end if;
         end;
      end loop;

      --  Fallback entries if catalog not yet populated
      if not Has_Smol then
         Append_Item
           (Items, Count,
            Make_Item
              (Raw_Id       => "smollm2-135m-q8_0.gguf",
               Name         => "SmolLM2 135M",
               Publisher    => "HuggingFaceTB",
               Release_Date => "2024-11-01",
               License      => "Apache-2.0",
               Tasks_Label  => "Summaries, Email Priority, Assistant",
               Primary_Task => "Language Model",
               Summary      => "Compact on-device language model for summaries, triage, and quick Q&A.",
               Quant        => "Q8_0",
               Pin          => "5a1395716f791374",
               Mode         => Models.Adapter.LLM_Adapted,
               Locality     => Models.Policy.Local_Standard,
               Size_MiB     => 138,
               Ram_MiB      => 320,
               Downloaded   => True,
               Loaded       => Ext_Loaded,
               Loadable     => True));
      end if;

      if not Has_Qwen then
         Append_Item
           (Items, Count,
            Make_Item
              (Raw_Id       => "qwen2.5-1.5b-instruct-q4_k_m.gguf",
               Name         => "Qwen 2.5 1.5B",
               Publisher    => "Qwen Team (Alibaba)",
               Release_Date => "2024-09-19",
               License      => "Apache-2.0",
               Tasks_Label  => "Summaries, Email Priority, Assistant",
               Primary_Task => "Language Model",
               Summary      => "Higher-accuracy local language model for writing, summaries, and email triage.",
               Quant        => "Q4_K_M",
               Pin          => "storehouse-verified",
               Mode         => Models.Adapter.LLM_Adapted,
               Locality     => Models.Policy.Local_Standard,
               Size_MiB     => 1068,
               Ram_MiB      => 1400,
               Downloaded   => False,
               Loaded       => False,
               Loadable     => True));
      end if;

      --  2. Built-in pure-Ada classifiers shipped with CuBit
      Append_Item
        (Items, Count,
         Make_Item
           (Raw_Id       => "ada.transformer.spam-q8",
            Name         => "Built-in Fast Filter",
            Publisher    => "CuBit Project",
            Release_Date => "2026-12-19",
            License      => "GPL-3.0-or-later",
            Tasks_Label  => "Spam Filter",
            Primary_Task => "Spam Filter",
            Summary      => "Tiny on-device neural spam classifier included with CuBit. Instant response.",
            Quant        => "Q8_0 (Ada)",
            Pin          => "built-in-signed",
            Mode         => Models.Adapter.Direct_Native,
            Locality     => Models.Policy.Local_Standard,
            Size_MiB     => 0,
            Ram_MiB      => 4,
            Downloaded   => True,
            Loaded       => True,
            Loadable     => False));

      Append_Item
        (Items, Count,
         Make_Item
           (Raw_Id       => "ada.linear.spam-f32",
            Name         => "Built-in Classic Filter",
            Publisher    => "CuBit Project",
            Release_Date => "2026-12-19",
            License      => "GPL-3.0-or-later",
            Tasks_Label  => "Spam Filter",
            Primary_Task => "Spam Filter",
            Summary      => "Lightweight classical linear spam classifier with minimal memory use.",
            Quant        => "F32 (Classical ML)",
            Pin          => "built-in-signed",
            Mode         => Models.Adapter.Direct_Native,
            Locality     => Models.Policy.Local_Standard,
            Size_MiB     => 0,
            Ram_MiB      => 1,
            Downloaded   => True,
            Loaded       => True,
            Loadable     => False));

      Append_Item
        (Items, Count,
         Make_Item
           (Raw_Id       => "ada.transformer.spam-q4-shld",
            Name         => "Built-in Shielded Filter",
            Publisher    => "CuBit Project",
            Release_Date => "2026-12-19",
            License      => "GPL-3.0-or-later",
            Tasks_Label  => "Spam Filter",
            Primary_Task => "Spam Filter",
            Summary      => "Zero-trace spam classifier that wipes working memory after every message.",
            Quant        => "Q4_0 (Zero-Trace)",
            Pin          => "built-in-signed",
            Mode         => Models.Adapter.Direct_Native,
            Locality     => Models.Policy.Local_Shielded,
            Size_MiB     => 0,
            Ram_MiB      => 2,
            Downloaded   => True,
            Loaded       => True,
            Loadable     => False));

      --  3. Optional Cloud Provider
      Append_Item
        (Items, Count,
         Make_Item
           (Raw_Id       => "cloud.llm-flagship",
            Name         => "Cloud Assistant",
            Publisher    => "External Provider",
            Release_Date => "Managed",
            License      => "Provider Terms",
            Tasks_Label  => "Spam Filter, Summaries, Assistant",
            Primary_Task => "Cloud API",
            Summary      => "Remote AI provider using your API key in Secrets. Blocked in Shielded zones.",
            Quant        => "Remote API",
            Pin          => "tls-1.3",
            Mode         => Models.Adapter.LLM_Adapted,
            Locality     => Models.Policy.Remote_Cloud,
            Size_MiB     => 0,
            Ram_MiB      => 0,
            Downloaded   => False,
            Loaded       => False,
            Loadable     => False));
   end Build_Items;

   function Privacy_Text (L : Models.Policy.Locality) return String is
     (case L is
         when Models.Policy.Local_Shielded => "Shielded",
         when Models.Policy.Local_Standard => "On-Device",
         when Models.Policy.Remote_LAN     => "Local Network",
         when Models.Policy.Remote_Cloud   => "Cloud");

   function Matches_Query (E : Library_Item; Query : String) return Boolean is
   begin
      if Query'Length = 0 then
         return True;
      end if;
      --  Explicit column-style filters for Downloaded ("downloaded", "downloaded:yes", "downloaded:no")
      if Compare_CI (Query, "downloaded") = 0
        or else Compare_CI (Query, "downloaded:yes") = 0
        or else Compare_CI (Query, "yes") = 0
      then
         return E.Downloaded;
      elsif Compare_CI (Query, "downloaded:no") = 0
        or else Compare_CI (Query, "not downloaded") = 0
        or else Compare_CI (Query, "no") = 0
      then
         return not E.Downloaded;
      end if;

      return Contains_CI (Name_Img (E), Query)
        or else Contains_CI (Publisher_Img (E), Query)
        or else Contains_CI (Tasks_Img (E), Query)
        or else Contains_CI (Primary_Img (E), Query)
        or else Contains_CI (Summary_Img (E), Query)
        or else Contains_CI (Raw_Id_Img (E), Query)
        or else Contains_CI (License_Img (E), Query)
        or else Contains_CI (Privacy_Text (E.Locality), Query)
        or else (E.Downloaded and then Contains_CI ("downloaded", Query))
        or else (E.Loaded and then Contains_CI ("in memory", Query));
   end Matches_Query;

   function Before
     (A, B      : Library_Item;
      Sort_By   : Sort_Field;
      Ascending : Boolean) return Boolean
   is
      Cmp : Integer := 0;
   begin
      case Sort_By is
         when Sort_Name =>
            Cmp := Compare_CI (Name_Img (A), Name_Img (B));
         when Sort_Interface =>
            Cmp := Compare_CI (Primary_Img (A), Primary_Img (B));
            if Cmp = 0 then
               Cmp := Compare_CI (Tasks_Img (A), Tasks_Img (B));
            end if;
            if Cmp = 0 then
               Cmp := Compare_CI (Name_Img (A), Name_Img (B));
            end if;
         when Sort_Publisher =>
            Cmp := Compare_CI (Publisher_Img (A), Publisher_Img (B));
            if Cmp = 0 then
               Cmp := Compare_CI (Name_Img (A), Name_Img (B));
            end if;
         when Sort_Size =>
            if A.Size_MiB < B.Size_MiB then
               Cmp := -1;
            elsif A.Size_MiB > B.Size_MiB then
               Cmp := 1;
            elsif A.Ram_MiB < B.Ram_MiB then
               Cmp := -1;
            elsif A.Ram_MiB > B.Ram_MiB then
               Cmp := 1;
            else
               Cmp := Compare_CI (Name_Img (A), Name_Img (B));
            end if;
         when Sort_Privacy =>
            if Models.Policy.Locality'Pos (A.Locality) < Models.Policy.Locality'Pos (B.Locality) then
               Cmp := -1;
            elsif Models.Policy.Locality'Pos (A.Locality) > Models.Policy.Locality'Pos (B.Locality) then
               Cmp := 1;
            else
               Cmp := Compare_CI (Name_Img (A), Name_Img (B));
            end if;
         when Sort_Downloaded =>
            if A.Downloaded and then not B.Downloaded then
               Cmp := -1;
            elsif not A.Downloaded and then B.Downloaded then
               Cmp := 1;
            else
               Cmp := Compare_CI (Name_Img (A), Name_Img (B));
            end if;
      end case;

      if Ascending then
         return Cmp < 0;
      else
         return Cmp > 0;
      end if;
   end Before;

   procedure Filter_And_Sort
     (Items           : Item_Array;
      Count           : Natural;
      Query           : String;
      Sort_By         : Sort_Field;
      Ascending       : Boolean;
      Visible         : out Index_Array;
      Visible_Count   : out Natural)
   is
   begin
      Visible := [others => 1];
      Visible_Count := 0;

      for I in 1 .. Count loop
         if Matches_Query (Items (I), Query) then
            Visible_Count := Visible_Count + 1;
            Visible (Visible_Count) := I;
         end if;
      end loop;

      --  Stable insertion sort
      for I in 2 .. Visible_Count loop
         declare
            Key : constant Positive := Visible (I);
            J   : Natural := I;
         begin
            while J > 1 and then Before (Items (Key), Items (Visible (J - 1)), Sort_By, Ascending) loop
               Visible (J) := Visible (J - 1);
               J := J - 1;
            end loop;
            Visible (J) := Key;
         end;
      end loop;
   end Filter_And_Sort;

end Models_Library;
