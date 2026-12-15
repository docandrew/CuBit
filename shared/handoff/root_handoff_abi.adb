------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Root_Handoff_ABI with SPARK_Mode is

   procedure Encode_Procmgr_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Procmgr_Meta)
   is
   begin
      SHA.Write_LE64 (Buf, Off + 0,  Meta.Active_Generation);
      SHA.Write_LE32 (Buf, Off + 8,  Meta.Process_Count);
      SHA.Write_LE32 (Buf, Off + 12, Meta.Role_Count);
      SHA.Write_LE32 (Buf, Off + 16, Meta.Plan_Entry_Count);
      SHA.Write_LE32 (Buf, Off + 20, Meta.Policy_Flags);
      SHA.Write_LE32 (Buf, Off + 24, Meta.Domain_Count);
      SHA.Write_LE32 (Buf, Off + 28, 0);
      SHA.Write_LE64 (Buf, Off + 32, Meta.Uptime_Ms);
      SHA.Write_LE64 (Buf, Off + 40, 0);
   end Encode_Procmgr_Meta;

   procedure Decode_Procmgr_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Procmgr_Meta;
      OK   : out Boolean)
   is
      M    : Procmgr_Meta;
      Pad1 : Unsigned_32;
      Pad2 : Unsigned_64;
   begin
      Meta := M;
      OK   := False;
      M.Active_Generation := SHA.Read_LE64 (Buf, Off + 0);
      M.Process_Count     := SHA.Read_LE32 (Buf, Off + 8);
      M.Role_Count        := SHA.Read_LE32 (Buf, Off + 12);
      M.Plan_Entry_Count  := SHA.Read_LE32 (Buf, Off + 16);
      M.Policy_Flags      := SHA.Read_LE32 (Buf, Off + 20);
      M.Domain_Count      := SHA.Read_LE32 (Buf, Off + 24);
      Pad1                := SHA.Read_LE32 (Buf, Off + 28);
      M.Uptime_Ms         := SHA.Read_LE64 (Buf, Off + 32);
      Pad2                := SHA.Read_LE64 (Buf, Off + 40);
      if Pad1 /= 0 or else Pad2 /= 0
        or else M.Process_Count > Max_Processes
        or else M.Role_Count > Max_Roles
      then
         return;
      end if;
      Meta := M;
      OK   := True;
   end Decode_Procmgr_Meta;

   procedure Encode_Process_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Process_Record)
   is
   begin
      SHA.Write_LE64 (Buf, Off + 0,  Item.PID);
      SHA.Write_LE64 (Buf, Off + 8,  Item.Domain_Id);
      SHA.Write_LE32 (Buf, Off + 16, Item.Plan_Index);
      SHA.Write_LE32 (Buf, Off + 20, Item.Flags);
      SHA.Write_LE32 (Buf, Off + 24, Unsigned_32 (Item.Identity_Length));
      SHA.Write_LE32 (Buf, Off + 28, 0);
      for I in 1 .. Max_Identity_Bytes loop
         if I <= Item.Identity_Length then
            Buf (Off + 32 + I - 1) := Unsigned_8 (Character'Pos (Item.Identity (I)));
         else
            Buf (Off + 32 + I - 1) := 0;
         end if;
      end loop;
   end Encode_Process_Record;

   procedure Decode_Process_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Process_Record;
      OK   : out Boolean)
   is
      P   : Process_Record;
      Len : Unsigned_32;
      Pad : Unsigned_32;
   begin
      Item := P;
      OK   := False;
      P.PID        := SHA.Read_LE64 (Buf, Off + 0);
      P.Domain_Id  := SHA.Read_LE64 (Buf, Off + 8);
      P.Plan_Index := SHA.Read_LE32 (Buf, Off + 16);
      P.Flags      := SHA.Read_LE32 (Buf, Off + 20);
      Len          := SHA.Read_LE32 (Buf, Off + 24);
      Pad          := SHA.Read_LE32 (Buf, Off + 28);
      if Pad /= 0 or else P.PID = 0 or else Len = 0 or else Len > Max_Identity_Bytes then
         return;
      end if;
      P.Identity_Length := Natural (Len);
      for I in 1 .. P.Identity_Length loop
         P.Identity (I) := Character'Val (Buf (Off + 32 + I - 1));
      end loop;
      Item := P;
      OK   := True;
   end Decode_Process_Record;

   procedure Encode_Role_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Role_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0, Item.Role_Id);
      SHA.Write_LE32 (Buf, Off + 4, Item.Flags);
      SHA.Write_LE64 (Buf, Off + 8, Item.PID);
   end Encode_Role_Record;

   procedure Decode_Role_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Role_Record;
      OK   : out Boolean)
   is
      R : Role_Record;
   begin
      Item := R;
      OK   := False;
      R.Role_Id := SHA.Read_LE32 (Buf, Off + 0);
      R.Flags   := SHA.Read_LE32 (Buf, Off + 4);
      R.PID     := SHA.Read_LE64 (Buf, Off + 8);
      if R.Role_Id = 0 or else R.PID = 0 then
         return;
      end if;
      Item := R;
      OK   := True;
   end Decode_Role_Record;

   procedure Encode_Device_Binding
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Device_Binding_Record)
   is
   begin
      Buf (Off + 0) := Item.PCI_Bus;
      Buf (Off + 1) := Item.PCI_Slot;
      Buf (Off + 2) := Item.PCI_Func;
      Buf (Off + 3) := Item.Interrupt_Mode;
      SHA.Write_LE16 (Buf, Off + 4,  Item.Ordinal);
      SHA.Write_LE16 (Buf, Off + 6,  Item.Flags);
      SHA.Write_LE64 (Buf, Off + 8,  Item.Driver_PID);
      SHA.Write_LE64 (Buf, Off + 16, Item.BAR0_Phys);
      SHA.Write_LE32 (Buf, Off + 24, Unsigned_32 (Item.Name_Length));
      SHA.Write_LE32 (Buf, Off + 28, 0);
      for I in 1 .. Max_Driver_Name loop
         if I <= Item.Name_Length then
            Buf (Off + 32 + I - 1) := Unsigned_8 (Character'Pos (Item.Driver_Name (I)));
         else
            Buf (Off + 32 + I - 1) := 0;
         end if;
      end loop;
   end Encode_Device_Binding;

   procedure Decode_Device_Binding
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Device_Binding_Record;
      OK   : out Boolean)
   is
      D   : Device_Binding_Record;
      Len : Unsigned_32;
      Pad : Unsigned_32;
   begin
      Item := D;
      OK   := False;
      D.PCI_Bus        := Buf (Off + 0);
      D.PCI_Slot       := Buf (Off + 1);
      D.PCI_Func       := Buf (Off + 2);
      D.Interrupt_Mode := Buf (Off + 3);
      D.Ordinal        := SHA.Read_LE16 (Buf, Off + 4);
      D.Flags          := SHA.Read_LE16 (Buf, Off + 6);
      D.Driver_PID     := SHA.Read_LE64 (Buf, Off + 8);
      D.BAR0_Phys      := SHA.Read_LE64 (Buf, Off + 16);
      Len              := SHA.Read_LE32 (Buf, Off + 24);
      Pad              := SHA.Read_LE32 (Buf, Off + 28);
      if Pad /= 0 or else D.PCI_Slot > 31 or else D.PCI_Func > 7
        or else D.Interrupt_Mode > 2
        or else Len = 0 or else Len > Max_Driver_Name
      then
         return;
      end if;
      D.Name_Length := Natural (Len);
      for I in 1 .. D.Name_Length loop
         D.Driver_Name (I) := Character'Val (Buf (Off + 32 + I - 1));
      end loop;
      Item := D;
      OK   := True;
   end Decode_Device_Binding;

   function Procmgr_State_Consistent
     (Meta  : Procmgr_Meta;
      Procs : Process_Array;
      Roles : Role_Array) return Boolean
   is
   begin
      if Meta.Process_Count /= Unsigned_32 (Procs'Length)
        or else Meta.Role_Count /= Unsigned_32 (Roles'Length)
      then
         return False;
      end if;

      for I in Procs'Range loop
         if Procs (I).PID = 0
           or else Procs (I).Identity_Length = 0
         then
            return False;
         end if;
         for J in Procs'Range loop
            if I /= J and then Procs (I).PID = Procs (J).PID then
               return False;
            end if;
            pragma Loop_Invariant
              (for all K in Procs'First .. J =>
                 (if I /= K then Procs (I).PID /= Procs (K).PID));
         end loop;
         pragma Loop_Invariant
           (for all M in Procs'First .. I =>
              Procs (M).PID /= 0
              and then Procs (M).Identity_Length in 1 .. Max_Identity_Bytes
              and then (for all J in Procs'Range =>
                          (if M /= J then Procs (M).PID /= Procs (J).PID)));
      end loop;

      for A in Roles'Range loop
         if Roles (A).Role_Id = 0 or else Roles (A).PID = 0 then
            return False;
         end if;
         for B in Roles'Range loop
            if A /= B and then Roles (A).Role_Id = Roles (B).Role_Id then
               return False;
            end if;
            pragma Loop_Invariant
              (for all Q in Roles'First .. B =>
                 (if A /= Q then Roles (A).Role_Id /= Roles (Q).Role_Id));
         end loop;
         pragma Loop_Invariant
           (for all P in Roles'First .. A =>
              Roles (P).Role_Id /= 0
              and then Roles (P).PID /= 0
              and then (for all B in Roles'Range =>
                          (if P /= B then Roles (P).Role_Id /= Roles (B).Role_Id)));
      end loop;
      return True;
   end Procmgr_State_Consistent;

   function Devmgr_Bindings_Consistent (Items : Binding_Array) return Boolean is
   begin
      for I in Items'Range loop
         if Items (I).PCI_Slot > 31
           or else Items (I).PCI_Func > 7
           or else Items (I).Interrupt_Mode > 2
           or else Items (I).Name_Length = 0
         then
            return False;
         end if;
         for J in Items'Range loop
            if I /= J
              and then Items (I).PCI_Bus = Items (J).PCI_Bus
              and then Items (I).PCI_Slot = Items (J).PCI_Slot
              and then Items (I).PCI_Func = Items (J).PCI_Func
            then
               return False;
            end if;
            pragma Loop_Invariant
              (for all K in Items'First .. J =>
                 (if I /= K then
                    not (Items (I).PCI_Bus = Items (K).PCI_Bus
                         and then Items (I).PCI_Slot = Items (K).PCI_Slot
                         and then Items (I).PCI_Func = Items (K).PCI_Func)));
         end loop;
         pragma Loop_Invariant
           (for all M in Items'First .. I =>
              Items (M).PCI_Slot <= 31
              and then Items (M).PCI_Func <= 7
              and then Items (M).Interrupt_Mode <= 2
              and then Items (M).Name_Length in 1 .. Max_Driver_Name
              and then (for all J in Items'Range =>
                          (if M /= J then
                             not (Items (M).PCI_Bus = Items (J).PCI_Bus
                                  and then Items (M).PCI_Slot = Items (J).PCI_Slot
                                  and then Items (M).PCI_Func = Items (J).PCI_Func))));
      end loop;
      return True;
   end Devmgr_Bindings_Consistent;

end Root_Handoff_ABI;
