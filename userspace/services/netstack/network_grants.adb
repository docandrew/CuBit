pragma Ada_2022;
package body Network_Grants with SPARK_Mode is

   --  The live (not retired) grant Owner holds under Tag, or 0.
   function Find (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Parent_Slot is
   begin
      if Owner /= No_Process and then Tag >= First_Grant_Tag then
         for I in State.Entries'Range loop
            if State.Entries (I).Owner = Owner and then State.Entries (I).Tag = Tag
              and then not State.Entries (I).Retired and then not State.Entries (I).Pending
            then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Find;

   --  Owner's grant Tag awaiting Place_Network, or 0.
   function Find_Pending (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Parent_Slot is
   begin
      if Owner /= No_Process and then Tag >= First_Grant_Tag then
         for I in State.Entries'Range loop
            if State.Entries (I).Owner = Owner and then State.Entries (I).Tag = Tag
              and then State.Entries (I).Pending
            then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Find_Pending;

   --  The grant (live or retired) under Tag, or 0.
   function Find_Tag (State : Table; Tag : Unsigned_64) return Parent_Slot is
   begin
      if Tag /= 0 then
         for I in State.Entries'Range loop
            if State.Entries (I).Tag = Tag then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Find_Tag;

   function Free_Slot (State : Table) return Parent_Slot is
   begin
      for I in State.Entries'Range loop
         if State.Entries (I).Tag = 0 then
            return I;
         end if;
      end loop;
      return 0;
   end Free_Slot;

   procedure Install
     (State : in out Table; Owner : Process_ID; Item : Scope;
      Capacity : Reservation; Tag : out Unsigned_64; Success : out Boolean)
   is
      Slot : constant Parent_Slot := Free_Slot (State);
   begin
      Tag := 0; Success := False;
      if Owner = No_Process or not Valid (Item) or State.Next_Tag > Last_Grant_Tag
        or Item.Connections > Capacity - State.Reserved or Slot = 0
      then
         return;
      end if;
      Tag := State.Next_Tag;
      State.Next_Tag := State.Next_Tag + 1;
      State.Reserved := State.Reserved + Item.Connections;
      State.Entries (Slot) := (Owner => Owner, Tag => Tag, Item => Item, others => <>);
      Success := True;
   end Install;

   procedure Install_Within
     (State : in out Table; Owner : Process_ID; Item : Scope;
      Launcher : Process_ID; Parent_Tag : Unsigned_64;
      Tag : out Unsigned_64; Success : out Boolean)
   is
      Parent : constant Parent_Slot := Find (State, Launcher, Parent_Tag);
      Slot : constant Parent_Slot := Free_Slot (State);
      Provisional : Scope;
   begin
      Tag := 0; Success := False;
      if Owner = No_Process or else State.Next_Tag > Last_Grant_Tag
        or else Parent = 0 or else Slot = 0
      then
         return;
      end if;
      --  Until Place_Network: the launcher's network, so the grant is a
      --  valid scope within the launcher's throughout.
      Provisional := (Item with delta Network => State.Entries (Parent).Item.Network,
                                      Prefix => State.Entries (Parent).Item.Prefix);
      if State.Entries (Parent).Depth = Grant_Depth'Last
        or else State.Entries (Parent).Children = Child_Count'Last
        or else not Valid (Provisional)
        or else not Includes
          (State.Entries (Parent).Item,
           (Provisional with delta Connections =>
              Natural'Min (Provisional.Connections, State.Entries (Parent).Item.Connections)))
      then
         return;
      end if;
      Tag := State.Next_Tag;
      State.Next_Tag := State.Next_Tag + 1;
      State.Entries (Slot) :=
        (Owner => Owner, Tag => Tag, Item => Provisional, Parent => Parent,
         Depth => State.Entries (Parent).Depth + 1, Pending => True,
         Requested_Prefix => Item.Prefix, others => <>);
      State.Entries (Parent).Children := State.Entries (Parent).Children + 1;
      Success := True;
   end Install_Within;

   procedure Place_Network
     (State : in out Table; Owner : Process_ID; Tag : Unsigned_64;
      Network : CuBit.Net_Address.Address; Success : out Boolean)
   is
      Slot : constant Parent_Slot := Find_Pending (State, Owner, Tag);
      Placed : Scope;
   begin
      Success := False;
      if Slot = 0 or else State.Entries (Slot).Parent = 0 then
         return;
      end if;
      Placed := (State.Entries (Slot).Item with delta
                   Network => Network, Prefix => State.Entries (Slot).Requested_Prefix);
      declare
         Parent_Item : constant Scope := State.Entries (State.Entries (Slot).Parent).Item;
      begin
         if not Valid (Placed) or else not Includes
           (Parent_Item, (Placed with delta Connections =>
                            Natural'Min (Placed.Connections, Parent_Item.Connections)))
         then
            return;
         end if;
      end;
      --  Nothing is open under a pending grant.
      State.Entries (Slot).Item := (Placed with delta Connections => State.Entries (Slot).Item.Connections);
      State.Entries (Slot).Pending := False;
      Success := True;
   end Place_Network;

   --  Free grant Slot (no children left), returning a root's reservation,
   --  and with it each retired ancestor this leaves childless.
   procedure Free (State : in out Table; Slot : Grant_Slot)
   with Pre  => Within_Limits (State),
        Post => Within_Limits (State) and State.Reserved <= State.Reserved'Old
   is
      Current : Grant_Slot := Slot;
      Parent : Parent_Slot;
   begin
      for Step in 1 .. Maximum_Depth loop
         pragma Loop_Invariant (Within_Limits (State));
         pragma Loop_Invariant (State.Reserved <= State.Reserved'Loop_Entry);
         Parent := State.Entries (Current).Parent;
         if Parent = 0 then
            State.Reserved := State.Reserved -
              Natural'Min (State.Reserved, State.Entries (Current).Item.Connections);
         end if;
         State.Entries (Current) := (others => <>);
         exit when Parent = 0;
         if State.Entries (Parent).Children > 0 then
            State.Entries (Parent).Children := State.Entries (Parent).Children - 1;
         end if;
         exit when not State.Entries (Parent).Retired or else State.Entries (Parent).Children > 0;
         Current := Parent;
      end loop;
   end Free;

   --  Owner gives up grant Slot: freed, or retired while scopes launched
   --  under it live.
   procedure Give_Up (State : in out Table; Slot : Grant_Slot)
   with Pre  => Within_Limits (State),
        Post => Within_Limits (State) and State.Reserved <= State.Reserved'Old
   is
   begin
      if State.Entries (Slot).Children > 0 then
         State.Entries (Slot).Owner := No_Process;
         State.Entries (Slot).Retired := True;
      else
         Free (State, Slot);
      end if;
   end Give_Up;

   procedure Release (State : in out Table; Owner : Process_ID; Tag : Unsigned_64) is
      Live : constant Parent_Slot := Find (State, Owner, Tag);
      Slot : constant Parent_Slot := (if Live /= 0 then Live else Find_Pending (State, Owner, Tag));
   begin
      if Slot /= 0 then
         Give_Up (State, Slot);
      end if;
   end Release;

   procedure Release_Owner
     (State : in out Table; Owner : Process_ID; Tags : out Tag_List)
   is
   begin
      Tags := [others => 0];
      if Owner = No_Process then
         return;
      end if;
      for I in State.Entries'Range loop
         pragma Loop_Invariant (Within_Limits (State));
         pragma Loop_Invariant (State.Reserved <= State.Reserved'Loop_Entry);
         if State.Entries (I).Owner = Owner and State.Entries (I).Tag /= 0
           and not State.Entries (I).Retired
         then
            Tags (I) := State.Entries (I).Tag;
            Give_Up (State, I);
         end if;
      end loop;
   end Release_Owner;

   function Owned (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Boolean is
     (Find (State, Owner, Tag) /= 0);

   function Scope_Of (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Scope is
     (if Find (State, Owner, Tag) = 0 then Denied_Scope
      else State.Entries (Find (State, Owner, Tag)).Item);

   function May_Resolve
     (State : Table; Owner : Process_ID; Tag : Unsigned_64) return Boolean is
     (Owned (State, Owner, Tag) and then
      Scope_Of (State, Owner, Tag).Action in Connect_TCP | Connect_UDP | Resolve and then
      Scope_Of (State, Owner, Tag).Resolve_Names);

   function Allows
     (State : Table; Owner : Process_ID; Tag : Unsigned_64; Action : Operation;
      Address : CuBit.Net_Address.Address; Port : Unsigned_16) return Boolean is
     (Owned (State, Owner, Tag) and then
      CuBit.Network_Authority.Allows (Scope_Of (State, Owner, Tag), Action, Address, Port));

   function Allows_Named
     (State : Table; Owner : Process_ID; Tag : Unsigned_64; Action : Operation;
      Port : Unsigned_16) return Boolean is
     (Owned (State, Owner, Tag) and then
      Scope_Of (State, Owner, Tag).Action = Action and then
      Action in Connect_TCP | Connect_UDP and then
      Scope_Of (State, Owner, Tag).Resolve_Names and then
      Port >= Scope_Of (State, Owner, Tag).First_Port and then
      Port <= Scope_Of (State, Owner, Tag).Last_Port);

   function In_Use (State : Table; Tag : Unsigned_64) return Connection_Count is
     (if Find_Tag (State, Tag) = 0 then 0 else State.Entries (Find_Tag (State, Tag)).Open);

   function Subtree_In_Use (State : Table; Tag : Unsigned_64) return Connection_Count is
     (if Find_Tag (State, Tag) = 0 then 0 else State.Entries (Find_Tag (State, Tag)).Used);

   function Limit (State : Table; Tag : Unsigned_64) return Connection_Count is
     (if Find_Tag (State, Tag) = 0 then 0
      else State.Entries (Find_Tag (State, Tag)).Item.Connections);

   procedure Charge
     (State : in out Table; Owner : Process_ID; Tag : Unsigned_64;
      Success : out Boolean; Full : out Unsigned_64)
   is
      Slot : constant Parent_Slot := Find (State, Owner, Tag);
      Current : Grant_Slot;
   begin
      Success := False;
      Full := 0;
      if Slot = 0 then
         return;
      end if;
      --  Every grant from this one to its root must have room. A chain is
      --  at most Maximum_Depth long (Install_Within).
      Current := Slot;
      if State.Entries (Slot).Open >= State.Entries (Slot).Item.Connections then
         Full := Tag;
         return;
      end if;
      for Step in 1 .. Maximum_Depth loop
         if State.Entries (Current).Used >= State.Entries (Current).Item.Connections then
            Full := State.Entries (Current).Tag;
            return;
         end if;
         exit when State.Entries (Current).Parent = 0;
         Current := State.Entries (Current).Parent;
      end loop;
      --  Count the channel in each. Every step is checked again, so the
      --  limits hold whatever the chain is.
      State.Entries (Slot).Open := State.Entries (Slot).Open + 1;
      Current := Slot;
      for Step in 1 .. Maximum_Depth loop
         pragma Loop_Invariant (Within_Limits (State));
         pragma Loop_Invariant (State.Reserved = State.Reserved'Loop_Entry);
         if State.Entries (Current).Used < State.Entries (Current).Item.Connections then
            State.Entries (Current).Used := State.Entries (Current).Used + 1;
         end if;
         exit when State.Entries (Current).Parent = 0;
         Current := State.Entries (Current).Parent;
      end loop;
      Success := True;
   end Charge;

   procedure Refund (State : in out Table; Tag : Unsigned_64) is
      Slot : constant Parent_Slot := Find_Tag (State, Tag);
      Current : Grant_Slot;
   begin
      if Slot = 0 then
         return;
      end if;
      if State.Entries (Slot).Open > 0 then
         State.Entries (Slot).Open := State.Entries (Slot).Open - 1;
      end if;
      Current := Slot;
      for Step in 1 .. Maximum_Depth loop
         pragma Loop_Invariant (Within_Limits (State));
         pragma Loop_Invariant (State.Reserved = State.Reserved'Loop_Entry);
         if State.Entries (Current).Used > 0 then
            State.Entries (Current).Used := State.Entries (Current).Used - 1;
         end if;
         exit when State.Entries (Current).Parent = 0;
         Current := State.Entries (Current).Parent;
      end loop;
   end Refund;
end Network_Grants;
