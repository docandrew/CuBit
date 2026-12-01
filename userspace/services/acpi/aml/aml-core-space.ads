-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The ACPI namespace: a tree of named nodes, each holding one Value.
--
-- Lookup of a child by (parent, name segment) is one hash probe and a
-- short chain walk. Children are kept in definition order (ACPI's _INI and
-- device enumeration order) by a doubly linked sibling list with a tail
-- pointer; hash chains are doubly linked too, so removing a node never
-- searches.
--
-- Every node records its owner (a loaded table, or one method invocation)
-- and is threaded on that owner's chain, newest first. Removing an owner's
-- nodes therefore takes children before their parents. That is how
-- method-local objects vanish when the method returns, and how Unload
-- removes a table's objects.
--
-- The namespace does not touch the object pool: a node's Value is handed
-- back to the caller whenever it is replaced or its node is removed, and
-- the caller releases it.
--
-- Every link is a Node_Index, so no walk can leave the node array, and
-- every walk is a bounded loop, so a damaged link cannot hang one.
-------------------------------------------------------------------------------
pragma Ada_2022;

generic
package AML.Core.Space with SPARK_Mode is

    Root : constant Node_Id := 1;

    --  Who created a node: a table load or a method invocation. The caller
    --  assigns these; the namespace only compares them.
    --  Never reused in practice: at a million calls a second, 2 ** 63 tags
    --  last some 290 000 years.
    type Owner_Tag is range 0 .. 2 ** 63 - 1;

    No_Owner : constant Owner_Tag := 0;

    type Node_Record is record
        Name         : Name_Segment := 0;
        Item         : Value        := Uninitialized_Value;
        Owner        : Owner_Tag    := No_Owner;
        Live         : Boolean      := False;
        Parent       : Node_Index   := No_Node;
        First_Child  : Node_Index   := No_Node;
        Last_Child   : Node_Index   := No_Node;
        Next_Sibling : Node_Index   := No_Node;
        Prev_Sibling : Node_Index   := No_Node;
        Hash_Next    : Node_Index   := No_Node;
        Hash_Prev    : Node_Index   := No_Node;
        Owner_Next   : Node_Index   := No_Node;   --  also the free-list link
        Generation   : Node_Generation := 0;    --  removals of nodes from this slot
    end record;

    type Node_Array   is array (Node_Id) of Node_Record;
    type Bucket_Array is array (Node_Id) of Node_Index;

    type Namespace is record
        Nodes     : Node_Array;
        Buckets   : Bucket_Array := [others => No_Node];
        Top       : Node_Index   := No_Node;
        Free_Head : Node_Index   := No_Node;
    end record;

    --  Makes a freshly allocated (default-initialized) namespace hold only
    --  the root. Works in place, never through a copy of the node array.
    procedure Initialize (Space : in out Namespace);

    function Is_Live (Space : Namespace; Node : Node_Id) return Boolean is
        (Space.Nodes (Node).Live);

    function Name_Of (Space : Namespace; Node : Node_Id) return Name_Segment is
        (Space.Nodes (Node).Name);

    function Parent_Of (Space : Namespace; Node : Node_Id) return Node_Index is
        (Space.Nodes (Node).Parent);

    function Value_Of (Space : Namespace; Node : Node_Id) return Value is
        (Space.Nodes (Node).Item);

    function Generation_Of (Space : Namespace; Node : Node_Id) return Node_Generation is
        (Space.Nodes (Node).Generation);

    function Owner_Of (Space : Namespace; Node : Node_Id) return Owner_Tag is
        (Space.Nodes (Node).Owner);

    function First_Child (Space : Namespace; Node : Node_Id) return Node_Index is
        (Space.Nodes (Node).First_Child);

    function Next_Sibling (Space : Namespace; Node : Node_Id) return Node_Index is
        (Space.Nodes (Node).Next_Sibling);

    --  The child of Parent named Name, or No_Node.
    function Child (Space : Namespace; Parent : Node_Id; Name : Name_Segment) return Node_Index;

    --  ACPI's search rule for a lone name segment: Scope, then each
    --  ancestor up to the root. No_Node if none has the name.
    function Search (Space : Namespace; Scope : Node_Id; Name : Name_Segment) return Node_Index;

    type Add_Status is (Added, Exists, Full);

    --  Adds a child of Parent named Name, holding Item, owned by Owner and
    --  threaded on the chain whose head is Owner_Head. On Added the node
    --  takes over Item; otherwise (a child of that name Exists, or the
    --  namespace is Full) nothing changes.
    procedure Add
        (Space      : in out Namespace;
         Parent     : Node_Id;
         Name       : Name_Segment;
         Item       : Value;
         Owner      : Owner_Tag;
         Owner_Head : in out Node_Index;
         Status     : out Add_Status);

    --  Stores Item in Node and hands back the Value it replaces.
    procedure Replace (Space : in out Namespace; Node : Node_Id; Item : Value; Old : out Value);

    --  Removes the newest node on the owner chain whose head is Owner_Head,
    --  handing back its Value; Removed is False once the chain is empty.
    procedure Remove_Newest
        (Space      : in out Namespace;
         Owner_Head : in out Node_Index;
         Item       : out Value;
         Removed    : out Boolean);

end AML.Core.Space;
