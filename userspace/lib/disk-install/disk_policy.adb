------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved declarative disk-policy predicate resolver and CCL parser.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Scanner; use CCL.Scanner;

package body Disk_Policy with SPARK_Mode is

   function Make_Text (S : String) return Bounded_Text is
      Result : Bounded_Text := (Length => S'Length, Data => [others => ' ']);
   begin
      for I in 0 .. S'Length - 1 loop
         pragma Loop_Invariant (Result.Length = S'Length);
         Result.Data (1 + I) := S (S'First + I);
      end loop;
      return Result;
   end Make_Text;

   function Verdict_Image (V : Resolve_Verdict) return String is
     (case V is
         when Resolved                => "resolved",
         when Needs_Confirmation      => "needs-confirmation",
         when No_Matching_System_Disk => "no-matching-system-disk",
         when Insufficient_Data_Disks => "insufficient-data-disks",
         when Invalid_Policy          => "invalid-policy");

   function Parse_Status_Image (S : Parse_Status) return String is
     (case S is
         when Parse_Valid          => "valid",
         when Parse_Empty          => "empty",
         when Parse_Too_Large      => "too-large",
         when Parse_Bad_Header     => "bad-header",
         when Parse_Syntax_Error   => "syntax-error",
         when Parse_Unknown_Key    => "unknown-key",
         when Parse_Bad_Value      => "bad-value",
         when Parse_Invalid_Policy => "invalid-policy");

   function Better_System_Candidate
     (Pref      : Disk_Preference;
      Candidate : Inventory_Disk;
      Current   : Inventory_Disk) return Boolean
   is
      C_Rank : constant Natural     := Bus_Rank (Candidate.Bus);
      B_Rank : constant Natural     := Bus_Rank (Current.Bus);
      C_Size : constant Unsigned_64 := Size_GiB (Candidate);
      B_Size : constant Unsigned_64 := Size_GiB (Current);
   begin
      case Pref is
         when Prefer_Fastest_Bus =>
            if C_Rank /= B_Rank then
               return C_Rank < B_Rank;
            elsif C_Size /= B_Size then
               return C_Size < B_Size;
            else
               return Candidate.Number < Current.Number;
            end if;
         when Prefer_Smallest_Matching =>
            if C_Size /= B_Size then
               return C_Size < B_Size;
            elsif C_Rank /= B_Rank then
               return C_Rank < B_Rank;
            else
               return Candidate.Number < Current.Number;
            end if;
         when Prefer_Largest_Matching =>
            if C_Size /= B_Size then
               return C_Size > B_Size;
            elsif C_Rank /= B_Rank then
               return C_Rank < B_Rank;
            else
               return Candidate.Number < Current.Number;
            end if;
      end case;
   end Better_System_Candidate;

   procedure Resolve
     (Policy    : Disk_Policy_Spec;
      Inventory : Disk_Inventory;
      Plan      : out Resolved_Plan;
      Verdict   : out Resolve_Verdict)
   is
      Found_Safe  : Boolean    := False;
      Found_Shape : Boolean    := False;
      Best_Idx    : Disk_Index := 1;
   begin
      Plan :=
        (Has_System_Disk => False,
         System_Disk     => 1,
         Data_Count      => 0,
         Data_Disks      => [others => 1],
         ESP_MiB         => Policy.ESP_MiB,
         Inode_Ratio     => Policy.Inode_Ratio);

      if not Policy_Valid (Policy) then
         Verdict := Invalid_Policy;
         return;
      end if;

      if Inventory.Count = 0 then
         Verdict := No_Matching_System_Disk;
         return;
      end if;

      --  Pass 1: Select best eligible system disk
      for I in 1 .. Inventory.Count loop
         pragma Loop_Invariant
           (if Found_Safe then
              Best_Idx <= Inventory.Count
              and then Matches_System (Policy, Inventory.Disks (Best_Idx))
              and then Inventory.Disks (Best_Idx).State /= State_Other_Data);
         if Matches_System_Shape (Policy, Inventory.Disks (I)) then
            Found_Shape := True;
            if State_Safe (Inventory.Disks (I).State, Policy.Allow_Reprovisionable) then
               if not Found_Safe
                 or else Better_System_Candidate (Policy.Preference,
                                                  Inventory.Disks (I),
                                                  Inventory.Disks (Best_Idx))
               then
                  Found_Safe := True;
                  Best_Idx   := I;
               end if;
            end if;
         end if;
      end loop;

      if not Found_Safe then
         if Found_Shape then
            Verdict := Needs_Confirmation;
         else
            Verdict := No_Matching_System_Disk;
         end if;
         return;
      end if;

      --  Pass 2: Collect eligible data disks (strictly disjoint from Best_Idx)
      if Policy.Data_Disks.Enabled then
         for I in 1 .. Inventory.Count loop
            pragma Loop_Invariant (Plan.Data_Count < I);
            pragma Loop_Invariant (Plan.Data_Count <= Policy.Data_Disks.Max_Count);
            pragma Loop_Invariant
              (for all K in 1 .. Plan.Data_Count =>
                 Plan.Data_Disks (K) < I
                 and then Plan.Data_Disks (K) <= Inventory.Count
                 and then Plan.Data_Disks (K) /= Best_Idx
                 and then Matches_Data (Policy.Data_Disks, Inventory.Disks (Plan.Data_Disks (K)))
                 and then Inventory.Disks (Plan.Data_Disks (K)).State /= State_Other_Data
                 and then (for all J in 1 .. K - 1 =>
                             Plan.Data_Disks (J) < Plan.Data_Disks (K)));

            if I /= Best_Idx
              and then Plan.Data_Count < Policy.Data_Disks.Max_Count
              and then Matches_Data (Policy.Data_Disks, Inventory.Disks (I))
            then
               Plan.Data_Count := Plan.Data_Count + 1;
               Plan.Data_Disks (Plan.Data_Count) := I;
            end if;
         end loop;

         if Plan.Data_Count < Policy.Data_Disks.Min_Count then
            Plan.Data_Count := 0;
            Plan.Has_System_Disk := False;
            Verdict := Insufficient_Data_Disks;
            return;
         end if;
      end if;

      Plan.Has_System_Disk := True;
      Plan.System_Disk     := Best_Idx;
      Verdict              := Resolved;
   end Resolve;

   ---------------------------------------------------------------------------
   --  SPARK-proved CCL parser for (disk-policy v1 ...) (reuses CCL.Scanner)
   ---------------------------------------------------------------------------

   procedure Parse_Bus_List
     (Source : String;
      Pos    : in out Positive;
      Mask   : out Bus_Mask;
      Status : out Parse_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Source_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if Status = Parse_Valid then Pos > Pos'Old)
   is
      Start_Pos : constant Positive := Pos;
      First   : Positive;
      Last    : Natural;
      OK      : Boolean;
      Any_Bus : Boolean := False;
   begin
      Mask   := [others => False];

      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos >= Start_Pos and then Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Parse_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            if not Any_Bus then
               Status := Parse_Bad_Value;
            else
               Status := Parse_Valid;
            end if;
            return;
         end if;

         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Parse_Bad_Value;
            return;
         end if;

         if Span_Equals (Source, First, Last, "nvme") then
            Mask (Bus_NVMe) := True;
         elsif Span_Equals (Source, First, Last, "ufs") then
            Mask (Bus_UFS) := True;
         elsif Span_Equals (Source, First, Last, "virtio") then
            Mask (Bus_VirtIO) := True;
         elsif Span_Equals (Source, First, Last, "sata") then
            Mask (Bus_SATA) := True;
         elsif Span_Equals (Source, First, Last, "usb") then
            Mask (Bus_USB) := True;
         else
            Status := Parse_Bad_Value;
            return;
         end if;
         Any_Bus := True;
      end loop;
   end Parse_Bus_List;

   procedure Parse_System_Section
     (Source : String;
      Pos    : in out Positive;
      Policy : in out Disk_Policy_Spec;
      Status : out Parse_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Source_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if Status = Parse_Valid then Pos > Pos'Old)
   is
      Start_Pos      : constant Positive := Pos;
      First, V_First : Positive;
      Last, V_Last   : Natural;
      OK             : Boolean;
      Val_U64        : Unsigned_64;
      Val_Bool       : Boolean;
      Mask           : Bus_Mask;
      Sub_Status     : Parse_Status;
   begin
      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos >= Start_Pos and then Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Parse_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            Status := Parse_Valid;
            return;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "bus") then
            Parse_Bus_List (Source, Pos, Mask, Sub_Status);
            if Sub_Status /= Parse_Valid then
               Status := Sub_Status;
               return;
            end if;
            Policy.Allowed_Buses := Mask;
         elsif Span_Equals (Source, First, Last, "min-gib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.Min_GiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "max-gib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.Max_GiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "allow-removable") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.Allow_Removable := Val_Bool;
         elsif Span_Equals (Source, First, Last, "allow-reprovisionable") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.Allow_Reprovisionable := Val_Bool;
         elsif Span_Equals (Source, First, Last, "prefer") then
            Read_Atom (Source, Pos, V_First, V_Last, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            if Span_Equals (Source, V_First, V_Last, "fastest") then
               Policy.Preference := Prefer_Fastest_Bus;
            elsif Span_Equals (Source, V_First, V_Last, "smallest") then
               Policy.Preference := Prefer_Smallest_Matching;
            elsif Span_Equals (Source, V_First, V_Last, "largest") then
               Policy.Preference := Prefer_Largest_Matching;
            else
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "esp-mib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.ESP_MiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "inode-ratio") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 > Unsigned_64 (Unsigned_32'Last) then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Policy.Inode_Ratio := Unsigned_32 (Val_U64);
         else
            Status := Parse_Unknown_Key;
            return;
         end if;
      end loop;
   end Parse_System_Section;

   procedure Parse_Data_Section
     (Source : String;
      Pos    : in out Positive;
      Data   : in out Data_Disk_Policy;
      Status : out Parse_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Source_Bytes
                and then Pos <= Source'Last + 1,
        Post => Pos >= Pos'Old and then Pos <= Source'Last + 1
                and then (if Status = Parse_Valid then Pos > Pos'Old)
   is
      Start_Pos  : constant Positive := Pos;
      First      : Positive;
      Last       : Natural;
      OK         : Boolean;
      Val_U64    : Unsigned_64;
      Val_Bool   : Boolean;
      Mask       : Bus_Mask;
      Sub_Status : Parse_Status;
   begin
      Data.Enabled := True;
      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos >= Start_Pos and then Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Parse_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            Status := Parse_Valid;
            return;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "bus") then
            Parse_Bus_List (Source, Pos, Mask, Sub_Status);
            if Sub_Status /= Parse_Valid then
               Status := Sub_Status;
               return;
            end if;
            Data.Allowed_Buses := Mask;
         elsif Span_Equals (Source, First, Last, "min-gib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Min_GiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "max-gib") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Max_GiB := Val_U64;
         elsif Span_Equals (Source, First, Last, "allow-removable") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Allow_Removable := Val_Bool;
         elsif Span_Equals (Source, First, Last, "allow-reprovisionable") then
            Read_Bool (Source, Pos, Val_Bool, OK);
            if not OK then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Allow_Reprovisionable := Val_Bool;
         elsif Span_Equals (Source, First, Last, "min-count") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 > Unsigned_64 (Max_Disks) then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Min_Count := Disk_Count (Val_U64);
         elsif Span_Equals (Source, First, Last, "max-count") then
            Read_U64 (Source, Pos, Val_U64, OK);
            if not OK or else Val_U64 > Unsigned_64 (Max_Disks) then
               Status := Parse_Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Status := Parse_Syntax_Error;
               return;
            end if;
            Data.Max_Count := Disk_Count (Val_U64);
         else
            Status := Parse_Unknown_Key;
            return;
         end if;
      end loop;
   end Parse_Data_Section;

   procedure Parse_Policy
     (Source : String;
      Policy : out Disk_Policy_Spec;
      Status : out Parse_Status)
   is
      Pos        : Positive := 1;
      First      : Positive;
      Last       : Natural;
      OK         : Boolean;
      Sub_Status : Parse_Status;
   begin
      Policy := (others => <>);

      if Source'Length = 0 then
         Status := Parse_Empty;
         return;
      end if;

      Skip_Whitespace (Source, Pos);
      if Pos > Source'Last then
         Status := Parse_Empty;
         return;
      end if;

      Expect_Char (Source, Pos, '(', OK);
      if not OK then
         Status := Parse_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "disk-policy") then
         Status := Parse_Bad_Header;
         return;
      end if;
      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "v1") then
         Status := Parse_Bad_Header;
         return;
      end if;

      loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos <= Source'Last + 1);
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Last then
            Status := Parse_Syntax_Error;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            exit;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Status := Parse_Syntax_Error;
            return;
         end if;

         if Span_Equals (Source, First, Last, "system") then
            Parse_System_Section (Source, Pos, Policy, Sub_Status);
            if Sub_Status /= Parse_Valid then
               Status := Sub_Status;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "data-disks") then
            Parse_Data_Section (Source, Pos, Policy.Data_Disks, Sub_Status);
            if Sub_Status /= Parse_Valid then
               Status := Sub_Status;
               return;
            end if;
         else
            Status := Parse_Unknown_Key;
            return;
         end if;
      end loop;

      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Last then
         Status := Parse_Syntax_Error;
         return;
      end if;

      if not Policy_Valid (Policy) then
         Status := Parse_Invalid_Policy;
         return;
      end if;

      Status := Parse_Valid;
   end Parse_Policy;

end Disk_Policy;
