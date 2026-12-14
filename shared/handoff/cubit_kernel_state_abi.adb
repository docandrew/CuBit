------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit_Kernel_State_ABI body (SPARK-proved wire codecs & admission).
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit_Kernel_State_ABI with SPARK_Mode is

   ---------------------------------------------------------------------------
   --  Continuation Classifier
   ---------------------------------------------------------------------------
   function Classify_Continuation
     (State              : Quiesced_Thread_State;
      Wait_Kind          : Quiesced_Wait_Kind;
      Wait_Activity_Only : Boolean;
      Frozen_Origin      : Continuation_Kind := Cont_User_Interrupt_Return)
      return Continuation_Kind
   is
   begin
      case State is
         when State_Ready =>
            return Cont_User_Interrupt_Return;

         when State_Suspended_Unstarted =>
            return Cont_Initial_Start;

         when State_Suspended_Frozen =>
            if Frozen_Origin = Cont_Invalid then
               return Cont_Invalid;
            else
               return Frozen_Origin;
            end if;

         when State_Sending | State_Waiting_For_Reply =>
            return Cont_Finish_Call;

         when State_Receiving =>
            if Wait_Activity_Only then
               return Cont_Finish_Wait_Activity;
            else
               return Cont_Finish_Receive;
            end if;

         when State_Futex_Waiting =>
            if Wait_Kind in Wait_Notification | Wait_Private_Word then
               return Cont_Finish_Wait_One;
            else
               return Cont_Invalid;
            end if;

         when State_Sleeping =>
            if Wait_Kind = Wait_Sleep then
               return Cont_Finish_Sleep;
            else
               return Cont_Invalid;
            end if;

         when State_Invalid_For_Freeze =>
            return Cont_Invalid;
      end case;
   end Classify_Continuation;

   ---------------------------------------------------------------------------
   --  Constant-time digest comparison
   ---------------------------------------------------------------------------
   function Digests_Equal (Left, Right : Digest_Bytes) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in Digest_Index loop
         Diff := Diff or (Left (I) xor Right (I));
         pragma Loop_Invariant
           ((Diff = 0) = (for all K in Digest_Index'First .. I => Left (K) = Right (K)));
      end loop;
      return Diff = 0;
   end Digests_Equal;

   ---------------------------------------------------------------------------
   --  Little-endian primitives
   ---------------------------------------------------------------------------
   procedure Put_U16
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_16)
   is
   begin
      Buf (Offset)     := Unsigned_8 (Value and 16#FF#);
      Buf (Offset + 1) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_32)
   is
   begin
      Buf (Offset)     := Unsigned_8 (Value and 16#FF#);
      Buf (Offset + 1) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
      Buf (Offset + 2) := Unsigned_8 (Shift_Right (Value, 16) and 16#FF#);
      Buf (Offset + 3) := Unsigned_8 (Shift_Right (Value, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_64)
   is
   begin
      Buf (Offset)     := Unsigned_8 (Value and 16#FF#);
      Buf (Offset + 1) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
      Buf (Offset + 2) := Unsigned_8 (Shift_Right (Value, 16) and 16#FF#);
      Buf (Offset + 3) := Unsigned_8 (Shift_Right (Value, 24) and 16#FF#);
      Buf (Offset + 4) := Unsigned_8 (Shift_Right (Value, 32) and 16#FF#);
      Buf (Offset + 5) := Unsigned_8 (Shift_Right (Value, 40) and 16#FF#);
      Buf (Offset + 6) := Unsigned_8 (Shift_Right (Value, 48) and 16#FF#);
      Buf (Offset + 7) := Unsigned_8 (Shift_Right (Value, 56) and 16#FF#);
   end Put_U64;

   function Get_U16 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_16 is
     (Unsigned_16 (Buf (Offset))
      or Shift_Left (Unsigned_16 (Buf (Offset + 1)), 8));

   function Get_U32 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_32 is
     (Unsigned_32 (Buf (Offset))
      or Shift_Left (Unsigned_32 (Buf (Offset + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Offset + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Offset + 3)), 24));

   function Get_U64 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_64 is
     (Unsigned_64 (Buf (Offset))
      or Shift_Left (Unsigned_64 (Buf (Offset + 1)), 8)
      or Shift_Left (Unsigned_64 (Buf (Offset + 2)), 16)
      or Shift_Left (Unsigned_64 (Buf (Offset + 3)), 24)
      or Shift_Left (Unsigned_64 (Buf (Offset + 4)), 32)
      or Shift_Left (Unsigned_64 (Buf (Offset + 5)), 40)
      or Shift_Left (Unsigned_64 (Buf (Offset + 6)), 48)
      or Shift_Left (Unsigned_64 (Buf (Offset + 7)), 56));

   ---------------------------------------------------------------------------
   --  Header codec (256 bytes, deterministic zero-padded tail)
   ---------------------------------------------------------------------------
   procedure Encode_Header
     (Header : Capsule_Header;
      Buf    : in out Byte_Buffer)
   is
   begin
      for I in 0 .. Header_Bytes - 1 loop
         Buf (I) := 0;
      end loop;

      Put_U64 (Buf, 0,   Header.Magic);
      Put_U16 (Buf, 8,   Header.ABI_Major_Ver);
      Put_U16 (Buf, 10,  Header.ABI_Minor_Ver);
      Put_U32 (Buf, 12,  Header.Header_Flags);
      Put_U32 (Buf, 16,  Header.Mode);
      Put_U32 (Buf, 20,  Header.Digest_Alg);
      Put_U64 (Buf, 24,  Header.Total_Bytes);
      Put_U32 (Buf, 32,  Header.Section_Count);
      Put_U32 (Buf, 36,  Header.Dir_Offset);
      Put_U64 (Buf, 40,  Header.Swap_Generation);
      Put_U64 (Buf, 48,  Header.Old_Kernel_Phys_Base);
      Put_U64 (Buf, 56,  Header.Old_Kernel_Bytes);
      Put_U64 (Buf, 64,  Header.New_Kernel_Phys_Base);
      Put_U64 (Buf, 72,  Header.New_Kernel_Bytes);
      Put_U64 (Buf, 80,  Header.New_Kernel_Phys_Delta);
      Put_U64 (Buf, 88,  Header.Trampoline_Code_Phys);
      Put_U64 (Buf, 96,  Header.Trampoline_Data_Phys);
      Put_U64 (Buf, 104, Header.Abort_Back_Entry_Virt);
      Put_U64 (Buf, 112, Header.Abort_Back_CR3);
      Put_U64 (Buf, 120, Header.Abort_Back_RSP);
      Put_U64 (Buf, 128, Header.Capsule_Dir_Phys);
      Put_U32 (Buf, 136, Header.Capsule_Page_Count);
      Put_U32 (Buf, 140, Header.Reserved_0);
      --  Bytes 144..151: reserved zero
      for I in Digest_Index loop
         Buf (Header_Digest_Offset + I) := Header.Digest (I);
      end loop;
      --  Bytes 200..255: reserved zero
   end Encode_Header;

   procedure Decode_Header
     (Buf     : Byte_Buffer;
      Header  : out Capsule_Header;
      Verdict : out Admission_Verdict)
   is
   begin
      Header := (others => <>);
      if Buf'Length < Header_Bytes then
         Verdict := Buffer_Too_Short;
         return;
      end if;

      Header.Magic                 := Get_U64 (Buf, 0);
      Header.ABI_Major_Ver         := Get_U16 (Buf, 8);
      Header.ABI_Minor_Ver         := Get_U16 (Buf, 10);
      Header.Header_Flags          := Get_U32 (Buf, 12);
      Header.Mode                  := Get_U32 (Buf, 16);
      Header.Digest_Alg            := Get_U32 (Buf, 20);
      Header.Total_Bytes           := Get_U64 (Buf, 24);
      Header.Section_Count         := Get_U32 (Buf, 32);
      Header.Dir_Offset            := Get_U32 (Buf, 36);
      Header.Swap_Generation       := Get_U64 (Buf, 40);
      Header.Old_Kernel_Phys_Base  := Get_U64 (Buf, 48);
      Header.Old_Kernel_Bytes      := Get_U64 (Buf, 56);
      Header.New_Kernel_Phys_Base  := Get_U64 (Buf, 64);
      Header.New_Kernel_Bytes      := Get_U64 (Buf, 72);
      Header.New_Kernel_Phys_Delta := Get_U64 (Buf, 80);
      Header.Trampoline_Code_Phys  := Get_U64 (Buf, 88);
      Header.Trampoline_Data_Phys  := Get_U64 (Buf, 96);
      Header.Abort_Back_Entry_Virt := Get_U64 (Buf, 104);
      Header.Abort_Back_CR3        := Get_U64 (Buf, 112);
      Header.Abort_Back_RSP        := Get_U64 (Buf, 120);
      Header.Capsule_Dir_Phys      := Get_U64 (Buf, 128);
      Header.Capsule_Page_Count    := Get_U32 (Buf, 136);
      Header.Reserved_0            := Get_U32 (Buf, 140);
      for I in Digest_Index loop
         Header.Digest (I) := Buf (Header_Digest_Offset + I);
      end loop;

      if Header.Magic /= Capsule_Magic then
         Verdict := Bad_Magic;
         return;
      end if;
      if Header.ABI_Major_Ver /= ABI_Major then
         Verdict := Unsupported_ABI_Major;
         return;
      end if;
      if Header.Mode /= Mode_Hot_Swap and then Header.Mode /= Mode_S4_Hibernate then
         Verdict := Unsupported_Mode;
         return;
      end if;
      if Header.Digest_Alg /= Digest_Alg_SHA256
        and then Header.Digest_Alg /= Digest_Alg_SHA384
      then
         Verdict := Unsupported_Digest_Alg;
         return;
      end if;
      if Header.Total_Bytes < Header_Bytes
        or else Header.Total_Bytes > Unsigned_64 (Max_Capsule_Bytes)
        or else Header.Total_Bytes > Unsigned_64 (Buf'Length)
        or else Natural (Header.Total_Bytes) > Buf'Length
      then
         Verdict := Invalid_Total_Size;
         return;
      end if;
      if Header.Section_Count > Max_Sections then
         Verdict := Too_Many_Sections;
         return;
      end if;
      if (Header.Dir_Offset mod 8) /= 0
        or else Header.Dir_Offset < Header_Bytes
        or else Header.Dir_Offset > Unsigned_32 (Max_Capsule_Bytes)
      then
         Verdict := Invalid_Directory_Bounds;
         return;
      end if;
      declare
         Dir_Bytes : constant Unsigned_64 :=
           Unsigned_64 (Header.Section_Count) * Section_Entry_Bytes;
      begin
         if Unsigned_64 (Header.Dir_Offset) > Header.Total_Bytes
           or else Dir_Bytes > Header.Total_Bytes - Unsigned_64 (Header.Dir_Offset)
           or else Natural (Header.Dir_Offset) > Natural (Header.Total_Bytes)
           or else Natural (Header.Section_Count) * Section_Entry_Bytes
                   > Natural (Header.Total_Bytes) - Natural (Header.Dir_Offset)
         then
            Verdict := Invalid_Directory_Bounds;
            return;
         end if;
      end;

      Verdict := Admitted;
   end Decode_Header;

   ---------------------------------------------------------------------------
   --  Section directory entries (32 bytes each)
   ---------------------------------------------------------------------------
   procedure Encode_Section_Entry
     (Entry_Item : Section_Entry;
      Buf        : in out Byte_Buffer;
      Offset     : Byte_Index)
   is
   begin
      Put_U32 (Buf, Offset,      Entry_Item.Kind);
      Put_U16 (Buf, Offset + 4,  Entry_Item.Version);
      Put_U16 (Buf, Offset + 6,  Entry_Item.Flags);
      Put_U64 (Buf, Offset + 8,  Entry_Item.Byte_Offset);
      Put_U64 (Buf, Offset + 16, Entry_Item.Byte_Length);
      Put_U64 (Buf, Offset + 24, Entry_Item.Record_Count);
   end Encode_Section_Entry;

   procedure Decode_Section_Entry
     (Buf        : Byte_Buffer;
      Offset     : Byte_Index;
      Entry_Item : out Section_Entry)
   is
   begin
      Entry_Item.Kind         := Get_U32 (Buf, Offset);
      Entry_Item.Version      := Get_U16 (Buf, Offset + 4);
      Entry_Item.Flags        := Get_U16 (Buf, Offset + 6);
      Entry_Item.Byte_Offset  := Get_U64 (Buf, Offset + 8);
      Entry_Item.Byte_Length  := Get_U64 (Buf, Offset + 16);
      Entry_Item.Record_Count := Get_U64 (Buf, Offset + 24);
   end Decode_Section_Entry;

   ---------------------------------------------------------------------------
   --  Full Structural Admission
   ---------------------------------------------------------------------------
   function Spans_Overlap (A_Off, A_Len, B_Off, B_Len : Unsigned_64) return Boolean
   with Pre => A_Len <= Unsigned_64'Last - A_Off
               and then B_Len <= Unsigned_64'Last - B_Off
   is
   begin
      if A_Len = 0 or else B_Len = 0 then
         return False;
      end if;
      return A_Off < B_Off + B_Len and then B_Off < A_Off + A_Len;
   end Spans_Overlap;

   procedure Admit_Capsule_Structure
     (Buf           : Byte_Buffer;
      Header        : out Capsule_Header;
      Directory     : out Section_Directory;
      Section_Total : out Natural;
      Verdict       : out Admission_Verdict)
   is
      Count     : Natural;
      Dir_End   : Unsigned_64;
   begin
      Directory     := [others => (others => <>)];
      Section_Total := 0;

      Decode_Header (Buf, Header, Verdict);
      if Verdict /= Admitted then
         return;
      end if;

      Count := Natural (Header.Section_Count);
      Dir_End := Unsigned_64 (Header.Dir_Offset)
                 + Unsigned_64 (Count) * Section_Entry_Bytes;

      declare
         Dir_Off   : constant Natural := Natural (Header.Dir_Offset);
         Total_Nat : constant Natural := Natural (Header.Total_Bytes);
      begin
         for I in 1 .. Count loop
            pragma Loop_Invariant
              (for all K in 1 .. I - 1 =>
                 Directory (K).Byte_Offset <= Unsigned_64 (Max_Capsule_Bytes)
                 and then Directory (K).Byte_Length <= Unsigned_64 (Max_Capsule_Bytes));

            declare
               Entry_Off : constant Byte_Index :=
                 Dir_Off + (I - 1) * Section_Entry_Bytes;
               Item      : Section_Entry;
            begin
               pragma Assert (Entry_Off <= Total_Nat - Section_Entry_Bytes);
               Decode_Section_Entry (Buf, Entry_Off, Item);

               if (Item.Byte_Offset mod 8) /= 0 then
                  Verdict := Invalid_Alignment;
                  return;
               end if;
               if Item.Byte_Offset > Header.Total_Bytes
                 or else Item.Byte_Length > Header.Total_Bytes - Item.Byte_Offset
               then
                  Verdict := Section_Out_Of_Bounds;
                  return;
               end if;
               if Item.Byte_Length > 0 and then Item.Byte_Offset < Dir_End then
                  Verdict := Section_Overlaps_Header;
                  return;
               end if;
               if Is_Mandatory (Item)
                 and then not Supported_Section_Version (Item.Kind, Item.Version)
               then
                  Verdict := Unsupported_Mandatory_Section;
                  return;
               end if;

               for J in 1 .. I - 1 loop
                  if Directory (J).Kind = Item.Kind then
                     Verdict := Duplicate_Section_Kind;
                     return;
                  end if;
                  if Spans_Overlap
                       (Directory (J).Byte_Offset, Directory (J).Byte_Length,
                        Item.Byte_Offset, Item.Byte_Length)
                  then
                     Verdict := Section_Overlaps_Sibling;
                     return;
                  end if;
               end loop;

               Directory (I) := Item;
            end;
         end loop;
      end;

      Section_Total := Count;
      Verdict       := Admitted;
   end Admit_Capsule_Structure;

   procedure Find_Section
     (Directory     : Section_Directory;
      Section_Total : Natural;
      Kind          : Section_Kind_Code;
      Found         : out Boolean;
      Item          : out Section_Entry)
   is
   begin
      Found := False;
      Item  := (others => <>);
      for I in 1 .. Section_Total loop
         if Directory (I).Kind = Kind then
            Found := True;
            Item  := Directory (I);
            return;
         end if;
      end loop;
   end Find_Section;

   ---------------------------------------------------------------------------
   --  RLE Buddy Run Codec (32 bytes)
   ---------------------------------------------------------------------------
   procedure Encode_Buddy_Run
     (Run    : Buddy_Run_V1;
      Buf    : in out Byte_Buffer;
      Offset : Byte_Index)
   is
   begin
      Put_U64 (Buf, Offset,      Run.First_PFN);
      Put_U32 (Buf, Offset + 8,  Run.Frame_Count);
      Put_U32 (Buf, Offset + 12, Run.Owner_PID);
      Put_U64 (Buf, Offset + 16, Run.Charge_Tag);
      Buf (Offset + 24) := Run.Block_State;
      Buf (Offset + 25) := Run.Block_Order;
      Buf (Offset + 26) := Run.Pin_Count;
      Buf (Offset + 27) := Run.Flags;
      Put_U32 (Buf, Offset + 28, Run.Reserved);
   end Encode_Buddy_Run;

   procedure Decode_Buddy_Run
     (Buf    : Byte_Buffer;
      Offset : Byte_Index;
      Run    : out Buddy_Run_V1;
      OK     : out Boolean)
   is
   begin
      Run.First_PFN   := Get_U64 (Buf, Offset);
      Run.Frame_Count := Get_U32 (Buf, Offset + 8);
      Run.Owner_PID   := Get_U32 (Buf, Offset + 12);
      Run.Charge_Tag  := Get_U64 (Buf, Offset + 16);
      Run.Block_State := Buf (Offset + 24);
      Run.Block_Order := Buf (Offset + 25);
      Run.Pin_Count   := Buf (Offset + 26);
      Run.Flags       := Buf (Offset + 27);
      Run.Reserved    := Get_U32 (Buf, Offset + 28);
      OK := Valid_Buddy_Run (Run);
   end Decode_Buddy_Run;

   ---------------------------------------------------------------------------
   --  RLE Capability Slot Codec (48 bytes)
   ---------------------------------------------------------------------------
   procedure Encode_Cap_Slot
     (Item   : Cap_Slot_Wire;
      Buf    : in out Byte_Buffer;
      Offset : Byte_Index)
   is
   begin
      Buf (Offset)     := Item.Op;
      Buf (Offset + 1) := Item.Slot_State;
      Buf (Offset + 2) := Item.Close_Cause;
      Buf (Offset + 3) := Item.Bound;
      Put_U16 (Buf, Offset + 4,  Item.Cap_Type);
      Put_U16 (Buf, Offset + 6,  Item.Cap_Rights);
      Put_U32 (Buf, Offset + 8,  Item.Count_Or_Next);
      Put_U32 (Buf, Offset + 12, Item.Slot_Gen);
      Put_U64 (Buf, Offset + 16, Item.Cap_Target_Id);
      Put_U64 (Buf, Offset + 24, Item.Cap_Tag);
      Put_U64 (Buf, Offset + 32, Item.Cap_Aux_0);
      Put_U64 (Buf, Offset + 40, Item.Cap_Aux_1);
   end Encode_Cap_Slot;

   procedure Decode_Cap_Slot
     (Buf    : Byte_Buffer;
      Offset : Byte_Index;
      Item   : out Cap_Slot_Wire;
      OK     : out Boolean)
   is
   begin
      Item.Op            := Buf (Offset);
      Item.Slot_State    := Buf (Offset + 1);
      Item.Close_Cause   := Buf (Offset + 2);
      Item.Bound         := Buf (Offset + 3);
      Item.Cap_Type      := Get_U16 (Buf, Offset + 4);
      Item.Cap_Rights    := Get_U16 (Buf, Offset + 6);
      Item.Count_Or_Next := Get_U32 (Buf, Offset + 8);
      Item.Slot_Gen      := Get_U32 (Buf, Offset + 12);
      Item.Cap_Target_Id := Get_U64 (Buf, Offset + 16);
      Item.Cap_Tag       := Get_U64 (Buf, Offset + 24);
      Item.Cap_Aux_0     := Get_U64 (Buf, Offset + 32);
      Item.Cap_Aux_1     := Get_U64 (Buf, Offset + 40);
      OK := Valid_Cap_Slot_Wire (Item);
   end Decode_Cap_Slot;

end CuBit_Kernel_State_ABI;
