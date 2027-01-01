with File_Locks;
with Byte_Range_Locks;
with CuBit.Process_IDs;
with Fs_Server.Access_Control; use Fs_Server.Access_Control;
with Fs_Server.Handles; use Fs_Server.Handles;
with Fs_Server.Replies; use Fs_Server.Replies;
with CuBit.Monotonic;

package body Fs_Server.Locks is

   package Table_Locks is new File_Locks (Capacity => MAX_OPEN_FILES);
   use type Table_Locks.Outcome;
   use type Table_Locks.Mode;

   package Byte_Locks is new Byte_Range_Locks (Lock_Capacity => 512, Wait_Capacity => 64);
   use type Byte_Locks.Outcome;
   use type Byte_Locks.Mode;
   use type Byte_Locks.Byte_Offset;
   use type Byte_Locks.Owner_ID;
   use type Byte_Locks.Object_Key;

   pragma Compile_Time_Error
     (Table_Locks.No_Deadline /= Wait_Forever, "a wait without deadline is Wait_Forever");
   pragma Compile_Time_Error
     (Byte_Locks.No_Deadline /= Wait_Forever, "a byte-lock wait without deadline is Wait_Forever");

   table : Table_Locks.Table;
   --  Where each waiting handle's answer goes.
   waitRoutes : array (Handle_Slot) of Reply_Route;

   byteTable : Byte_Locks.Table;
   byteWaitRoutes : array (Byte_Locks.Wait_Slot) of Reply_Route;

   LOCK_MODES : constant Unsigned_32 := FQ.Lock_Shared + FQ.Lock_Exclusive;
   LOCK_OPTIONS : constant Unsigned_32 := LOCK_MODES + FQ.Lock_Wait;
   BYTE_LOCK_MODES : constant Unsigned_32 := 3;   --  1=Shared, 2=Exclusive, 3=Unlock
   BYTE_LOCK_OPTIONS : constant Unsigned_32 := BYTE_LOCK_MODES + FQ.Lock_Wait;

   function keyOf (slot : Handle_Slot) return Table_Locks.Object_Key is
     (Table_Locks.Object_Key (objectOf ((files (slot).volume, files (slot).inodeNum))));

   function byteKeyOf (slot : Handle_Slot) return Byte_Locks.Object_Key is
     (Byte_Locks.Object_Key (objectOf ((files (slot).volume, files (slot).inodeNum))));

   function byteOwnerOf (owner : Process_ID) return Byte_Locks.Owner_ID is
     (Byte_Locks.Owner_ID (CuBit.Process_IDs.To_Word (owner)));

   function byteRangeStop (startPos, lenBytes : Unsigned_64) return Byte_Locks.Byte_Offset is
     (if lenBytes = 0 or else lenBytes > Unsigned_64'Last - startPos
      then Byte_Locks.Infinity
      else Byte_Locks.Byte_Offset (startPos + lenBytes));

   procedure answerByteWait (slot : Byte_Locks.Wait_Slot; label : Unsigned_32) is
      saved : constant Reply_Route := curRoute;
   begin
      if byteWaitRoutes (slot).queue /= No_Client_Queue then
         curRoute := byteWaitRoutes (slot);
         answerEntry (label, 0, 0);
         curRoute := saved;
      end if;
      byteWaitRoutes (slot) := (others => <>);
   end answerByteWait;

   procedure settleByte (object : Byte_Locks.Object_Key) is
      granted : Byte_Locks.Wait_Slot;
      result  : Byte_Locks.Outcome;
      found   : Boolean;
   begin
      for round in Byte_Locks.Wait_Slot loop
         Byte_Locks.Settle_One (byteTable, object, granted, result, found);
         exit when not found;
         answerByteWait
           (granted, (if result = Byte_Locks.Granted then REPLY_OK else REPLY_NO_SPACE));
      end loop;
   end settleByte;

   --  Answer slot's wait (once) on its queue.
   procedure answerWait (slot : Handle_Slot; label : Unsigned_32) is
      saved : constant Reply_Route := curRoute;
   begin
      if waitRoutes (slot).queue /= No_Client_Queue then
         curRoute := waitRoutes (slot);
         answerEntry (label, 0, 0);
         curRoute := saved;
      end if;
      waitRoutes (slot) := (others => <>);
   end answerWait;

   --  Grant the waiters of a file in arrival order while they fit.
   procedure settle (object : Table_Locks.Object_Key) is
      granted : Table_Locks.Slot;
      found : Boolean;
   begin
      for round in Handle_Slot loop
         Table_Locks.Settle (table, object, granted, found);
         exit when not found;
         answerWait (granted, REPLY_OK);
      end loop;
   end settle;

   procedure handleLock (q : Client_Queue_Index; r : FQ.Request) is
      owner : constant Process_ID := clientQueues (q).owner;
      slot : constant Integer := resolveHandle (r.Handle, owner, FILE_OBJECT);
      modes : constant Unsigned_32 := r.Options and LOCK_MODES;
      result : Table_Locks.Outcome;
      released : Boolean;
   begin
      if ownerDomainFrozen (owner) then
         sendReply (owner, REPLY_ACCESS_DENIED, 0);
         return;
      elsif slot < 0 then
         sendReply (owner, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      elsif (r.Options and not LOCK_OPTIONS) /= 0
        or else (modes /= FQ.Lock_Shared and then modes /= FQ.Lock_Exclusive)
        or else Table_Locks.Waiting (table, slot)
      then
         sendReply (owner, REPLY_ERR, 0);
         return;
      elsif files (slot).filesystemKind /= BACKEND_FILESYSTEM then
         sendReply (owner, REPLY_UNSUPPORTED_OBJECT, 0);
         return;
      end if;
      Table_Locks.Request
        (table, slot, keyOf (slot),
         (if modes = FQ.Lock_Shared then Table_Locks.Shared else Table_Locks.Exclusive),
         Wait => (r.Options and FQ.Lock_Wait) /= 0, Until_At => r.Spare_2,
         Result => result, Released => released);
      case result is
         when Table_Locks.Granted =>
            sendReply (owner, REPLY_OK, 0);
         when Table_Locks.Busy =>
            sendReply (owner, REPLY_BUSY, 0);
         when Table_Locks.Queued =>
            waitRoutes (slot) := curRoute;   --  answered when the wait ends
      end case;
      if released then
         settle (keyOf (slot));
      end if;
   end handleLock;

   procedure endHandle (slot : Handle_Slot) is
      wasHeld, wasWaiting : Boolean;
   begin
      Table_Locks.Release (table, slot, wasHeld, wasWaiting);
      if wasWaiting then
         answerWait (slot, REPLY_CANCELLED);
      end if;
      if wasHeld or else wasWaiting then
         settle (Table_Locks.Object_Of (table, slot));
      end if;
   end endHandle;

   procedure handleUnlock (q : Client_Queue_Index; handleWord : Unsigned_64) is
      owner : constant Process_ID := clientQueues (q).owner;
      slot : constant Integer := resolveHandle (handleWord, owner, FILE_OBJECT);
   begin
      if ownerDomainFrozen (owner) then
         sendReply (owner, REPLY_ACCESS_DENIED, 0);
         return;
      elsif slot < 0 then
         sendReply (owner, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      end if;
      endHandle (slot);
      sendReply (owner, REPLY_OK, 0);
   end handleUnlock;

   procedure handleByteLock (q : Client_Queue_Index; r : FQ.Request) is
      owner   : constant Process_ID := clientQueues (q).owner;
      slot    : constant Integer := resolveHandle (r.Handle, owner, FILE_OBJECT);
      modes   : constant Unsigned_32 := r.Options and BYTE_LOCK_MODES;
      startB  : constant Byte_Locks.Byte_Offset := Byte_Locks.Byte_Offset (r.Position);
      stopB   : constant Byte_Locks.Byte_Offset := byteRangeStop (r.Position, r.Length);
      wanted  : Byte_Locks.Mode;
      result  : Byte_Locks.Outcome;
      wSlot   : Byte_Locks.Wait_Slot;
      changed : Boolean;
   begin
      if ownerDomainFrozen (owner) then
         sendReply (owner, REPLY_ACCESS_DENIED, 0);
         return;
      elsif slot < 0 then
         sendReply (owner, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      elsif (r.Options and not BYTE_LOCK_OPTIONS) /= 0
        or else modes not in FQ.Lock_Shared | FQ.Lock_Exclusive | FQ.Byte_Lock_Unlock
        or else startB >= stopB
      then
         sendReply (owner, REPLY_ERR, 0);
         return;
      elsif files (slot).filesystemKind /= BACKEND_FILESYSTEM then
         sendReply (owner, REPLY_UNSUPPORTED_OBJECT, 0);
         return;
      end if;

      wanted :=
        (case modes is
           when FQ.Lock_Shared    => Byte_Locks.Shared,
           when FQ.Lock_Exclusive => Byte_Locks.Exclusive,
           when others            => Byte_Locks.Unlocked);
      Byte_Locks.Set_Lock
        (T         => byteTable,
         Owner     => byteOwnerOf (owner),
         Object    => byteKeyOf (slot),
         Start     => startB,
         Stop      => stopB,
         Wanted    => wanted,
         Wait      => (r.Options and FQ.Lock_Wait) /= 0,
         Until_At  => r.Spare_2,
         Result    => result,
         Queued_At => wSlot,
         Changed   => changed);
      case result is
         when Byte_Locks.Granted =>
            sendReply (owner, REPLY_OK, 0);
         when Byte_Locks.Busy =>
            sendReply (owner, REPLY_BUSY, 0);
         when Byte_Locks.No_Space =>
            sendReply (owner, REPLY_NO_SPACE, 0);
         when Byte_Locks.Queued =>
            byteWaitRoutes (wSlot) := curRoute;
      end case;
      if changed then
         settleByte (byteKeyOf (slot));
      end if;
   end handleByteLock;

   procedure handleByteGetLock (q : Client_Queue_Index; r : FQ.Request) is
      type Query_Wire is record
         Mode   : Unsigned_32;
         Pid    : Integer_32;
         Start  : Unsigned_64;
         Length : Unsigned_64;
      end record with Convention => C;
      for Query_Wire use record
         Mode   at 0 range 0 .. 31;
         Pid    at 4 range 0 .. 31;
         Start  at 8 range 0 .. 63;
         Length at 16 range 0 .. 63;
      end record;
      pragma Compile_Time_Error
        (Query_Wire'Size /= FQ.Byte_Lock_Query_Bytes * 8, "Byte_Lock_Query_Bytes mismatch");

      owner    : constant Process_ID := clientQueues (q).owner;
      slot     : constant Integer := resolveHandle (r.Handle, owner, FILE_OBJECT);
      modes    : constant Unsigned_32 := r.Options and LOCK_MODES;
      startB   : constant Byte_Locks.Byte_Offset := Byte_Locks.Byte_Offset (r.Position);
      stopB    : constant Byte_Locks.Byte_Offset := byteRangeStop (r.Position, r.Length);
      conflict : Boolean;
      blocker  : Byte_Locks.Lock_Entry;
      wire     : Query_Wire := (Mode => 0, Pid => 0, Start => 0, Length => 0);
   begin
      if ownerDomainFrozen (owner) then
         sendReply (owner, REPLY_ACCESS_DENIED, 0);
         return;
      elsif slot < 0 then
         sendReply (owner, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      elsif (r.Options and not LOCK_MODES) /= 0
        or else (modes /= FQ.Lock_Shared and then modes /= FQ.Lock_Exclusive)
        or else startB >= stopB
        or else not FQ.In_Arena (r.Arena_Offset, FQ.Byte_Lock_Query_Bytes, clientQueues (q).arenaBytes)
      then
         sendReply (owner, REPLY_ERR, 0);
         return;
      elsif files (slot).filesystemKind /= BACKEND_FILESYSTEM then
         sendReply (owner, REPLY_UNSUPPORTED_OBJECT, 0);
         return;
      end if;

      Byte_Locks.Query
        (T        => byteTable,
         Owner    => byteOwnerOf (owner),
         Object   => byteKeyOf (slot),
         Start    => startB,
         Stop     => stopB,
         Wanted   => (if modes = FQ.Lock_Shared then Byte_Locks.Shared else Byte_Locks.Exclusive),
         Conflict => conflict,
         Blocker  => blocker);
      if conflict then
         declare
            blockerPid : constant Process_ID :=
              CuBit.Process_IDs.From_Word (Unsigned_64 (blocker.Owner));
         begin
            wire.Mode := (if blocker.Held = Byte_Locks.Shared then FQ.Lock_Shared
                          else FQ.Lock_Exclusive);
            wire.Pid := (if CuBit.Process_IDs.Is_Process (blockerPid)
                         then Integer_32 (CuBit.Process_IDs.POSIX_Of (blockerPid))
                         else 0);
            wire.Start := Unsigned_64 (blocker.Start);
            wire.Length := (if blocker.Stop = Byte_Locks.Infinity then 0
                            else Unsigned_64 (blocker.Stop - blocker.Start));
         end;
      end if;

      declare
         target : Query_Wire with Import,
           Address => clientQueues (q).arena + Storage_Offset (r.Arena_Offset);
      begin
         target := wire;
      end;
      sendReply (owner, REPLY_OK, FQ.Byte_Lock_Query_Bytes);
   end handleByteGetLock;

   procedure lockHandleGone (slot : Natural) is
      releasedByte : Boolean := False;
   begin
      if slot in Handle_Slot then
         if Table_Locks.Held (table, slot) /= Table_Locks.Unlocked
           or else Table_Locks.Waiting (table, slot)
         then
            endHandle (slot);
         end if;
         if files (slot).active and then files (slot).filesystemKind = BACKEND_FILESYSTEM
           and then files (slot).ownerPID /= No_Process
         then
            declare
               obj : constant Byte_Locks.Object_Key := byteKeyOf (slot);
               own : constant Byte_Locks.Owner_ID := byteOwnerOf (files (slot).ownerPID);
               wasWaiting : Boolean;
            begin
               Byte_Locks.Release_Object (byteTable, own, obj, releasedByte);
               if byteTable.Waiting_Count > 0 then
                  for w in Byte_Locks.Wait_Slot loop
                     if byteTable.Waiters (w).Waiting
                       and then byteTable.Waiters (w).Owner = own
                       and then byteTable.Waiters (w).Object = obj
                     then
                        Byte_Locks.Cancel_Wait (byteTable, w, wasWaiting);
                        if wasWaiting then
                           answerByteWait (w, REPLY_CANCELLED);
                        end if;
                     end if;
                  end loop;
               end if;
               if releasedByte then
                  settleByte (obj);
               end if;
            end;
         end if;
      end if;
   end lockHandleGone;

   procedure forgetLockWaits (q : Client_Queue_Index) is
      wasWaiting : Boolean;
   begin
      if table.Waiting_Count > 0 then
         for slot in Handle_Slot loop
            if waitRoutes (slot).queue = q then
               waitRoutes (slot) := (others => <>);
               Table_Locks.Cancel_Wait (table, slot, wasWaiting);
               if wasWaiting then
                  settle (Table_Locks.Object_Of (table, slot));
               end if;
            end if;
         end loop;
      end if;
      if byteTable.Waiting_Count > 0 then
         for w in Byte_Locks.Wait_Slot loop
            if byteWaitRoutes (w).queue = q then
               declare
                  obj : constant Byte_Locks.Object_Key := byteTable.Waiters (w).Object;
               begin
                  byteWaitRoutes (w) := (others => <>);
                  Byte_Locks.Cancel_Wait (byteTable, w, wasWaiting);
                  if wasWaiting then
                     settleByte (obj);
                  end if;
               end;
            end if;
         end loop;
      end if;
   end forgetLockWaits;

   procedure expireLockWaits is
      expired  : Table_Locks.Slot;
      bExpired : Byte_Locks.Wait_Slot;
      found    : Boolean;
      now      : Unsigned_64;
   begin
      if table.Waiting_Count = 0 and then byteTable.Waiting_Count = 0 then
         return;
      end if;
      now := CuBit.Monotonic.Milliseconds;
      if table.Waiting_Count > 0 then
         for round in Handle_Slot loop
            Table_Locks.Expire (table, now, expired, found);
            exit when not found;
            answerWait (expired, REPLY_DEADLINE);
            settle (Table_Locks.Object_Of (table, expired));
         end loop;
      end if;
      if byteTable.Waiting_Count > 0 then
         for round in Byte_Locks.Wait_Slot loop
            Byte_Locks.Expire (byteTable, now, bExpired, found);
            exit when not found;
            declare
               obj : constant Byte_Locks.Object_Key := byteTable.Waiters (bExpired).Object;
            begin
               answerByteWait (bExpired, REPLY_DEADLINE);
               settleByte (obj);
            end;
         end loop;
      end if;
   end expireLockWaits;

   function nextLockDeadline return Unsigned_64 is
      dFlock : constant Unsigned_64 :=
        (if table.Waiting_Count = 0 then Wait_Forever else Table_Locks.Earliest_Deadline (table));
      dByte  : constant Unsigned_64 :=
        (if byteTable.Waiting_Count = 0 then Wait_Forever else Byte_Locks.Earliest_Deadline (byteTable));
   begin
      return Unsigned_64'Min (dFlock, dByte);
   end nextLockDeadline;

   procedure exportLocks
     (Items : out FS_Handoff_ABI.Lock_Record_Array;
      Count : out Natural)
   is
      N : Natural := 0;
   begin
      Items := [others => (others => <>)];
      for slot in Handle_Slot loop
         declare
            M : constant Table_Locks.Mode := Table_Locks.Held (table, slot);
         begin
            if M /= Table_Locks.Unlocked and then N < Items'Length then
               Items (Items'First + N) :=
                 (Slot       => Unsigned_32 (slot),
                  Object_Key => Unsigned_64 (Table_Locks.Object_Of (table, slot)),
                  Mode       => (if M = Table_Locks.Shared
                                 then FS_Handoff_ABI.Lock_Mode_Shared
                                 else FS_Handoff_ABI.Lock_Mode_Exclusive));
               N := N + 1;
            end if;
         end;
      end loop;
      Count := N;
   end exportLocks;

   procedure adoptLocks
     (Items : FS_Handoff_ABI.Lock_Record_Array;
      OK    : out Boolean)
   is
      Result   : Table_Locks.Outcome;
      Released : Boolean;
   begin
      if Items'Length > FS_Handoff_ABI.Max_Locks
        or else not FS_Handoff_ABI.Locks_Consistent (Items)
      then
         OK := False;
         return;
      end if;

      table := (Slots => [others => (others => <>)], Next_Order => 1, Waiting_Count => 0);
      waitRoutes := [others => (others => <>)];

      for I in Items'Range loop
         declare
            Slot : constant Handle_Slot := Handle_Slot (Items (I).Slot);
            Mode : constant Table_Locks.Lock_Mode :=
              (if Items (I).Mode = FS_Handoff_ABI.Lock_Mode_Shared
               then Table_Locks.Shared
               else Table_Locks.Exclusive);
         begin
            Table_Locks.Request
              (T        => table,
               S        => Slot,
               Object   => Table_Locks.Object_Key (Items (I).Object_Key),
               Wanted   => Mode,
               Wait     => False,
               Until_At => Table_Locks.No_Deadline,
               Result   => Result,
               Released => Released);
            if Result /= Table_Locks.Granted then
               OK := False;
               return;
            end if;
         end;
      end loop;
      OK := True;
   end adoptLocks;

end Fs_Server.Locks;
