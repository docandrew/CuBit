------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Block_Ring_Layout with SPARK_Mode is

   function Decode_Submission
     (Item        : Submission_Request;
      State       : Device_State;
      Arena_Bytes : Unsigned_64) return Decoded_Submission
   is
      Count       : constant Unsigned_64 := Unsigned_64 (Item.Block_Count);
      Offset      : constant Unsigned_64 := Unsigned_64 (Item.Arena_Offset);
      Is_Write    : Boolean;
      Use_FUA     : Boolean;
      Total_Bytes : Unsigned_64;
      Request     : Transfer_Request;
   begin
      if State.Presence /= Available or else Item.Reserved /= 0 then
         return (Kind => Rejected);
      end if;

      if Item.Opcode = Op_Flush then
         if Item.Flags = Flag_None
           and then Item.First_Block = 0
           and then Item.Block_Count = 0
           and then Item.Arena_Offset = 0
           and then Flushes (State)
         then
            return (Kind => Flush);
         end if;
         return (Kind => Rejected);
      end if;

      if Item.Opcode /= Op_Read and then Item.Opcode /= Op_Write then
         return (Kind => Rejected);
      end if;

      Is_Write := Item.Opcode = Op_Write;
      if Is_Write and then Offers (State, FEATURE_READ_ONLY) then
         return (Kind => Refused_Read_Only);
      end if;

      Use_FUA := Is_Write and then Item.Flags = Flag_FUA;
      if (Item.Flags /= Flag_None
          and then not (Use_FUA and then Offers (State, FEATURE_FUA)))
        or else Count = 0
        or else Count > State.Max_Transfer
        or else Item.First_Block >= State.Blocks
        or else Count > State.Blocks - Item.First_Block
        or else Offset > Arena_Bytes
      then
         return (Kind => Rejected);
      end if;

      Request :=
        (Direction         => (if Is_Write then Device_Write else Device_Read),
         First_Block       => Item.First_Block,
         Count             => Count,
         Block_Bytes       => State.Logical_Size,
         Force_Unit_Access => Use_FUA);

      Total_Bytes := Bytes (Request);
      if Total_Bytes > Arena_Bytes - Offset then
         return (Kind => Rejected);
      end if;

      return (Kind => Transfer, Data => Request, Arena_Offset => Offset);
   end Decode_Submission;

   procedure Note_Ring_Armed (G : in out Wait_Guard; Idx : Ring_Index) is
   begin
      G.Armed (Idx) := True;
   end Note_Ring_Armed;

   procedure Abort_Arm (G : in out Wait_Guard) is
   begin
      G.Armed   := [others => False];
      G.Checked := False;
   end Abort_Arm;

   procedure Note_Control_Checked (G : in out Wait_Guard) is
   begin
      G.Checked := True;
   end Note_Control_Checked;

   procedure Complete_Sleep (G : in out Wait_Guard) is
   begin
      G.Armed   := [others => False];
      G.Checked := False;
   end Complete_Sleep;

   procedure Lemma_Sleep_Requires_Every_Active_Ring_Armed
     (Active : Slot_Mask; Idx : Ring_Index)
   is
      G : Wait_Guard := Begin_Arm (Active);
   begin
      pragma Assert (All_Disarmed (G));
      pragma Assert (not Sleep_Allowed (G));
      for I in Ring_Index loop
         if Active (I) then
            Note_Ring_Armed (G, I);
         end if;
         pragma Loop_Invariant
           (Active_Mask (G) = Active
            and then not Control_Checked (G)
            and then (for all J in Ring_Index'First .. I =>
                        (if Active (J) then Is_Armed (G, J))));
      end loop;
      pragma Assert (All_Active_Armed (G));
      pragma Assert (Is_Armed (G, Idx));
      Note_Control_Checked (G);
      pragma Assert (Sleep_Allowed (G));
      Complete_Sleep (G);
      pragma Assert (All_Disarmed (G));
      pragma Assert (not Sleep_Allowed (G));
   end Lemma_Sleep_Requires_Every_Active_Ring_Armed;

end CuBit.Block_Ring_Layout;
