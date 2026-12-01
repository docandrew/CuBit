-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The ACPI namespace tree.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package body AML.Core.Space with SPARK_Mode is

    --  Fibonacci hashing of (parent, name); any spread is correct, a good
    --  one keeps chains short.
    Hash_Multiplier : constant Interfaces.Unsigned_64 := 16#9E37_79B9_7F4A_7C15#;

    function Bucket_Of (Parent : Node_Id; Name : Name_Segment) return Node_Id is
        Mixed  : constant Interfaces.Unsigned_64 :=
            (Interfaces.Unsigned_64 (Parent) * Hash_Multiplier) xor Interfaces.Unsigned_64 (Name);
        --  The top 31 bits carry the multiplier's best mixing.
        Folded : constant Natural := Natural (Interfaces.Shift_Right (Mixed, 33));
    begin
        return Folded mod Node_Count + 1;
    end Bucket_Of;

    procedure Initialize (Space : in out Namespace) is
    begin
        Space.Top := Root;
        Space.Free_Head := No_Node;
        Space.Nodes (Root) :=
            (Name => Root_Segment,
             Item => (Kind => Scope_Kind, Node => Root, others => <>),
             Live => True,
             others => <>);
    end Initialize;

    function Child (Space : Namespace; Parent : Node_Id; Name : Name_Segment) return Node_Index is
        Node : Node_Index := Space.Buckets (Bucket_Of (Parent, Name));
    begin
        for Step in 1 .. Node_Count loop
            exit when Node = No_Node;

            if Space.Nodes (Node).Parent = Parent and then Space.Nodes (Node).Name = Name then
                return Node;
            end if;

            Node := Space.Nodes (Node).Hash_Next;
        end loop;

        return No_Node;
    end Child;

    function Search (Space : Namespace; Scope : Node_Id; Name : Name_Segment) return Node_Index is
        Node  : Node_Id := Scope;
        Found : Node_Index;
    begin
        for Step in 1 .. Node_Count loop
            Found := Child (Space, Node, Name);

            if Found /= No_Node then
                return Found;
            end if;

            exit when Space.Nodes (Node).Parent = No_Node;
            Node := Space.Nodes (Node).Parent;
        end loop;

        return No_Node;
    end Search;

    procedure Add
        (Space      : in out Namespace;
         Parent     : Node_Id;
         Name       : Name_Segment;
         Item       : Value;
         Owner      : Owner_Tag;
         Owner_Head : in out Node_Index;
         Status     : out Add_Status)
    is
        Bucket : constant Node_Id := Bucket_Of (Parent, Name);
        Last   : constant Node_Index := Space.Nodes (Parent).Last_Child;
        Head   : constant Node_Index := Space.Buckets (Bucket);
        Node   : Node_Index;
    begin
        if Child (Space, Parent, Name) /= No_Node then
            Status := Exists;
            return;
        end if;

        if Space.Free_Head /= No_Node then
            Node := Space.Free_Head;
            Space.Free_Head := Space.Nodes (Node).Owner_Next;
        elsif Space.Top < Node_Count then
            Space.Top := Space.Top + 1;
            Node := Space.Top;
        else
            Status := Full;
            return;
        end if;

        Space.Nodes (Node) :=
            (Name         => Name,
             Item         => Item,
             Owner        => Owner,
             Live         => True,
             Parent       => Parent,
             Prev_Sibling => Last,
             Hash_Next    => Head,
             Owner_Next   => Owner_Head,
             Generation   => Space.Nodes (Node).Generation,
             others       => <>);

        if Last /= No_Node then
            Space.Nodes (Last).Next_Sibling := Node;
        else
            Space.Nodes (Parent).First_Child := Node;
        end if;

        Space.Nodes (Parent).Last_Child := Node;

        if Head /= No_Node then
            Space.Nodes (Head).Hash_Prev := Node;
        end if;

        Space.Buckets (Bucket) := Node;
        Owner_Head := Node;
        Status := Added;
    end Add;

    procedure Replace (Space : in out Namespace; Node : Node_Id; Item : Value; Old : out Value) is
    begin
        Old := Space.Nodes (Node).Item;
        Space.Nodes (Node).Item := Item;
    end Replace;

    --  Takes Node off its hash chain.
    procedure Unhash (Space : in out Namespace; Node : Node_Id) is
        Prev : constant Node_Index := Space.Nodes (Node).Hash_Prev;
        Next : constant Node_Index := Space.Nodes (Node).Hash_Next;
    begin
        if Prev /= No_Node then
            Space.Nodes (Prev).Hash_Next := Next;
        elsif Space.Nodes (Node).Parent /= No_Node then
            --  No predecessor: Node heads its bucket, if it is hashed at all
            --  (a node cut off from its parent is not).
            declare
                Bucket : constant Node_Id := Bucket_Of (Space.Nodes (Node).Parent, Space.Nodes (Node).Name);
            begin
                if Space.Buckets (Bucket) = Node then
                    Space.Buckets (Bucket) := Next;
                end if;
            end;
        end if;

        if Next /= No_Node then
            Space.Nodes (Next).Hash_Prev := Prev;
        end if;

        Space.Nodes (Node).Hash_Next := No_Node;
        Space.Nodes (Node).Hash_Prev := No_Node;
    end Unhash;

    procedure Remove_Newest
        (Space      : in out Namespace;
         Owner_Head : in out Node_Index;
         Item       : out Value;
         Removed    : out Boolean)
    is
        Node   : Node_Id;
        Parent : Node_Index;
        Prev   : Node_Index;
        Next   : Node_Index;
        Child  : Node_Index;
    begin
        Item := Uninitialized_Value;
        Removed := False;

        if Owner_Head = No_Node then
            return;
        end if;

        Node := Owner_Head;
        Owner_Head := Space.Nodes (Node).Owner_Next;
        Item := Space.Nodes (Node).Item;
        Parent := Space.Nodes (Node).Parent;
        Prev := Space.Nodes (Node).Prev_Sibling;
        Next := Space.Nodes (Node).Next_Sibling;

        --  Out of the parent's child list.
        if Prev /= No_Node then
            Space.Nodes (Prev).Next_Sibling := Next;
        elsif Parent /= No_Node then
            Space.Nodes (Parent).First_Child := Next;
        end if;

        if Next /= No_Node then
            Space.Nodes (Next).Prev_Sibling := Prev;
        elsif Parent /= No_Node then
            Space.Nodes (Parent).Last_Child := Prev;
        end if;

        Unhash (Space, Node);

        --  Children owned by someone else (a later table's Scope into this
        --  one) stay alive on their own owner's chain, but are cut off so
        --  no lookup can reach them through a reused node.
        Child := Space.Nodes (Node).First_Child;

        for Step in 1 .. Node_Count loop
            exit when Child = No_Node;
            Unhash (Space, Child);
            Space.Nodes (Child).Parent := No_Node;
            Space.Nodes (Child).Prev_Sibling := No_Node;
            Next := Space.Nodes (Child).Next_Sibling;
            Space.Nodes (Child).Next_Sibling := No_Node;
            Child := Next;
        end loop;

        --  The slot's next generation; one at the last is retired, so no
        --  value naming a node from it can ever name another.
        if Space.Nodes (Node).Generation < Node_Generation'Last then
            Space.Nodes (Node) :=
                (Owner_Next => Space.Free_Head, Generation => Space.Nodes (Node).Generation + 1, others => <>);
            Space.Free_Head := Node;
        else
            Space.Nodes (Node) := (Generation => Node_Generation'Last, others => <>);
        end if;

        Removed := True;
    end Remove_Newest;

end AML.Core.Space;
