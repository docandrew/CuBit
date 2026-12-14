------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Kernel_Upgrades - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Messages;

package body CuBit.Handles.Kernel_Upgrades is

   package K renames CuBit.Handles.Kernel;

   function Decode_Outcome (Word : Unsigned_64; Valid : out Boolean) return ABI.Outcome;

   procedure Invoke
     (Object : Kernel_Upgrade;
      Op     : ABI.Operation;
      W0, W1, W2, W3 : Unsigned_64;
      Msg    : out CuBit.Messages.Message;
      OK     : out Boolean);

   function Decode_Outcome (Word : Unsigned_64; Valid : out Boolean) return ABI.Outcome is
   begin
      for O in ABI.Outcome loop
         if ABI.Outcome_Word (O) = Word then
            Valid := True;
            return O;
         end if;
      end loop;
      Valid := False;
      return ABI.Malformed;
   end Decode_Outcome;

   procedure Invoke
     (Object : Kernel_Upgrade;
      Op     : ABI.Operation;
      W0, W1, W2, W3 : Unsigned_64;
      Msg    : out CuBit.Messages.Message;
      OK     : out Boolean)
   is
      Result : Unsigned_64;
   begin
      Msg := CuBit.Messages.NULL_MESSAGE;
      Msg.tag.label  := ABI.Label_Of (Op);
      Msg.tag.length := 4;
      Msg.words      := [W0, W1, W2, W3];
      Result := K.Call
        (K.Call_Endpoint,
         K.Word (Object),
         Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
         0,
         CuBit.Messages.Wait_Forever);
      OK := Result /= 0
        and then Result /= Unsigned_64'Last
        and then Msg.tag.label = ABI.Label_Of (Op)
        and then Msg.tag.length = 4;
   end Invoke;

   function Query_Status (Object : Kernel_Upgrade) return Status_Info is
      Msg   : CuBit.Messages.Message;
      OK    : Boolean;
      Valid : Boolean;
      Outc  : ABI.Outcome;
   begin
      Invoke (Object, ABI.Query_Status, 0, 0, 0, 0, Msg, OK);
      if not OK then
         return (others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      if not Valid then
         return (others => <>);
      end if;
      return
        (Answered        => True,
         Outcome         => Outc,
         Swap_Generation => Msg.words (ABI.Generation_Word_Idx),
         Phase_Code      => Msg.words (ABI.Phase_Word_Idx),
         ABI_Packed      => Msg.words (ABI.ABI_Word_Idx));
   end Query_Status;

   function Query_Identity (Object : Kernel_Upgrade) return Identity_Info is
      Msg   : CuBit.Messages.Message;
      OK    : Boolean;
      Valid : Boolean;
      Outc  : ABI.Outcome;
   begin
      Invoke (Object, ABI.Query_Identity, 0, 0, 0, 0, Msg, OK);
      if not OK then
         return (others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      if not Valid then
         return (others => <>);
      end if;
      return
        (Answered       => True,
         Outcome        => Outc,
         Version_Packed => Msg.words (1),
         Phys_Base      => Msg.words (2),
         Commit_Word0   => Msg.words (3));
   end Query_Identity;

   function Stage
     (Object    : Kernel_Upgrade;
      ELF_Mem   : MO.Memory;
      ELF_Bytes : Unsigned_64;
      Sig_Mem   : MO.Memory   := MO.No_Memory;
      Sig_Bytes : Unsigned_64 := 0) return Stage_Info
   is
      Msg      : CuBit.Messages.Message;
      OK       : Boolean;
      Valid    : Boolean;
      Outc     : ABI.Outcome;
      Sig_Word : constant Unsigned_64 :=
        (if MO.Valid (Sig_Mem) then MO.Word_Of (Sig_Mem) else 0);
   begin
      Invoke
        (Object,
         ABI.Stage,
         MO.Word_Of (ELF_Mem),
         ELF_Bytes,
         Sig_Word,
         Sig_Bytes,
         Msg,
         OK);
      if not OK then
         return (others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      if not Valid then
         return (others => <>);
      end if;
      return
        (Answered        => True,
         Outcome         => Outc,
         Staged_Phys     => Msg.words (1),
         Staged_Bytes    => Msg.words (2),
         Next_Generation => Msg.words (3));
   end Stage;

   function Abort_Stage (Object : Kernel_Upgrade) return ABI.Outcome is
      Msg   : CuBit.Messages.Message;
      OK    : Boolean;
      Valid : Boolean;
      Outc  : ABI.Outcome;
   begin
      Invoke (Object, ABI.Abort_Stage, 0, 0, 0, 0, Msg, OK);
      if not OK then
         return ABI.Malformed;
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      return (if Valid then Outc else ABI.Malformed);
   end Abort_Stage;

   function Commit
     (Object        : Kernel_Upgrade;
      Watchdog_Ms   : Unsigned_64 := 30_000;
      Dry_Run_Abort : Boolean     := False) return Commit_Info
   is
      Msg   : CuBit.Messages.Message;
      OK    : Boolean;
      Valid : Boolean;
      Outc  : ABI.Outcome;
      Flags : constant Unsigned_64 :=
        (if Dry_Run_Abort then ABI.Commit_Flag_Dry_Run_Abort else 0);
   begin
      Invoke (Object, ABI.Commit, Watchdog_Ms, Flags, 0, 0, Msg, OK);
      if not OK then
         return (others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      if not Valid then
         return (others => <>);
      end if;
      return
        (Answered          => True,
         Outcome           => Outc,
         Target_Generation => Msg.words (1));
   end Commit;

   function Confirm_Healthy
     (Object     : Kernel_Upgrade;
      Generation : Unsigned_64) return Confirm_Info
   is
      Msg   : CuBit.Messages.Message;
      OK    : Boolean;
      Valid : Boolean;
      Outc  : ABI.Outcome;
   begin
      Invoke (Object, ABI.Confirm_Healthy, Generation, 0, 0, 0, Msg, OK);
      if not OK then
         return (others => <>);
      end if;
      Outc := Decode_Outcome (Msg.words (ABI.Outcome_Word_Idx), Valid);
      if not Valid then
         return (others => <>);
      end if;
      return
        (Answered        => True,
         Outcome         => Outc,
         Reclaimed       => Msg.words (1) /= 0,
         Reclaimed_Base  => Msg.words (2),
         Reclaimed_Bytes => Msg.words (3));
   end Confirm_Healthy;

end CuBit.Handles.Kernel_Upgrades;
