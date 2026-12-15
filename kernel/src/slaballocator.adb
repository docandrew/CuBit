-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2020 Jon Andrew
--
-- Slab Allocator for fast allocation of fixed-size objects
-------------------------------------------------------------------------------
with System; use System;

package body SlabAllocator
    with SPARK_Mode => On
is

    -- function "+" (Left : System.Address; Right : Natural) return System.Address;
    -- pragma Convention (Intrinsic, "+");
    -- pragma Inline_Always ("+");
    -- pragma Pure_Function ("+");

    ---------------------------------------------------------------------------
    -- addStorage
    -- Take an underlying block of physical memory, add it to our list of
    -- blocks and create free nodes throughout that block, expanding our
    -- available storage.
    ---------------------------------------------------------------------------
    -- Caller holds pool.mutex, or is initializing an unpublished pool.
    procedure insertFreeNodeLocked (pool : in out Slab; addr : System.Address)
      with SPARK_Mode => Off
    is
        newNode : FreeNode with Import, Address => addr;
        nextNode : FreeNode with Import, Address => pool.freeList.next;
    begin
        newNode.prev := nextNode.prev;
        newNode.next := pool.freeList.next;
        pool.freeList.next := addr;
        nextNode.prev := addr;
        pool.numFree := pool.numFree + 1;
    end insertFreeNodeLocked;

    procedure addStorage (pool : in out Slab; success : out Boolean)
      with SPARK_Mode => Off is
        blockAddr    : System.Address;
        objsPerBlock : constant Storage_Count := BuddyAllocator.blockSize (pool.blockOrder) / pool.paddedSize;
    begin
        success := False;
        if pool.numBlocks = pool.blocks'Length then
            return;
        end if;
        -- Allocate a new block
        -- println ("SlabAllocator: Allocating block ");
        BuddyAllocator.alloc (pool.blockOrder, blockAddr);
        -- print ("SlabAllocator: Allocated block at "); println (blockAddr);

        if blockAddr = System.Null_Address then
            return;
        end if;

        pool.numBlocks := pool.numBlocks + 1;
        pool.blocks(pool.numBlocks) := blockAddr;

        -- Create freeNodes at each spot we'd like to allocate an object from
        for index in 0..objsPerBlock - 1
        loop
            -- print ("SlabAllocator: adding free node at "); println (blockAddr + (index * pool.paddedSize));
            -- Do not re-enter the public, locking Deallocate path: expansion
            -- from Allocate already owns the mutex.
            insertFreeNodeLocked (pool, blockAddr + (index * pool.paddedSize));
        end loop;
        success := True;
    end addStorage;

    ---------------------------------------------------------------------------
    -- setup
    ---------------------------------------------------------------------------
    procedure setup (pool      : in out Slab;
                     objSize   : in System.Storage_Elements.Storage_Count;
                     capacity  : in Natural;
                     alignment : in System.Storage_Elements.Storage_Offset := 0)
    with
        SPARK_Mode => Off
    is
        minSize : System.Storage_Elements.Storage_Count;
        success : Boolean;
    begin
        pool.numFree := 0;
        pool.initialized := False;
        pool.numBlocks := 0;

        pool.objSize := objSize;
        if alignment < 0 then
            raise BadAlignmentException with "Negative slab alignment";
        end if;
        pool.alignment := alignment;

        -- We need each object to use at least as much storage as the free node
        if objSize < FreeNode'Size then
            minSize := FreeNode'Size;
        else
            minSize := objSize;
        end if;

        -- First object should always be aligned since it's at the beginning of
        -- the storage block. We add padding to the end to ensure that the
        -- next object will be aligned.
        pool.paddedSize := minSize / 8 + (if minSize mod 8 = 0 then 0 else 1);
        if pool.alignment /= 0 then
            pool.paddedSize := pool.paddedSize +
                ((pool.alignment - pool.paddedSize mod pool.alignment) mod pool.alignment);
        end if;
        
        --pool.objSize    := objSize;
        pool.blockOrder := BuddyAllocator.getOrder (pool.paddedSize * Storage_Count(capacity));
        -- print ("SlabAllocator.setup: getting storage for "); print (capacity); print (" objects, padded size: "); println (Natural(pool.paddedSize));
        -- print ("SlabAllocator.setup: using block order "); println (Integer(pool.blockOrder));

        -- Link the list head to itself to start
        pool.freeList.prev := pool.freeList'Address;
        pool.freeList.next := pool.freeList'Address;

        addStorage (pool, success);
        if not success then
            raise OutOfMemoryException with "Slab setup could not allocate physical memory";
        end if;
        pool.initialized := True;

    end setup;


    ---------------------------------------------------------------------------
    -- Teardown
    ---------------------------------------------------------------------------
    procedure teardown (pool : in out Slab) with
        SPARK_Mode => On
    is
    begin
        for b in 1..pool.numBlocks loop
            BuddyAllocator.free (pool.blockOrder, pool.blocks(b));
            pool.blocks(b) := System.Null_Address;
            pragma Loop_Invariant
              (pool.numBlocks = pool.numBlocks'Loop_Entry and then
               BuddyAllocator."=" (pool.blockOrder, pool.blockOrder'Loop_Entry) and then
               (for all c in b + 1 .. pool.numBlocks =>
                  pool.blocks (c) = pool.blocks'Loop_Entry (c)));
        end loop;

        pool.initialized := False;
        pool.numFree     := 0;
        pool.numBlocks   := 0;
    end teardown;

    ---------------------------------------------------------------------------
    -- hasFree
    ---------------------------------------------------------------------------
    function hasFree (pool : in Slab) return Boolean is
    begin
        if pool.numFree = 0 and pool.numBlocks = Config.MAX_SLAB_EXPAND_TIMES then
            return False;
        end if;

        return True;
    end hasFree;

    ---------------------------------------------------------------------------
    -- Allocate
    ---------------------------------------------------------------------------
    procedure tryAllocate (pool : in out Slab; addr : out System.Address)
    with
        SPARK_Mode => Off -- lock-protected in-band free-list overlays
    is
        success : Boolean;
    begin
        addr := System.Null_Address;
        if not pool.initialized then
            raise NotInitializedException with "Allocate: Slab not initialized with call to setup";
        end if;

        Spinlocks.enterCriticalSection (pool.mutex);

        if pool.numFree = 0 then
            addStorage (pool, success);
            if not success then
                Spinlocks.exitCriticalSection (pool.mutex);
                return;
            end if;
        end if;

        -- out param - first free node in the list
        addr := pool.freeList.next;

        linkNext: declare
            -- Capture addresses only after locking AND any expansion. An
            -- earlier overlay can refer to an object another CPU allocated.
            oldNode : FreeNode with Import, Address => pool.freeList.next;
            nextBlock : aliased FreeNode
                with Import, Address => oldNode.next;
        begin
            -- fwd link to next block in list
            pool.freeList.next := oldNode.next;

            -- link next block back to head
            nextBlock.prev := oldNode.prev;
        end linkNext;

        pool.numFree := pool.numFree - 1;

        Spinlocks.exitCriticalSection (pool.mutex);
    end tryAllocate;

    procedure Allocate (pool     : in out Slab;
                        addr     : out System.Address;
                        ignore_1 : in System.Storage_Elements.Storage_Count := 0;
                        ignore_2 : in System.Storage_Elements.Storage_Count := 0)
      with SPARK_Mode => Off
    is
    begin
        tryAllocate (pool, addr);
        if addr = System.Null_Address then
            -- GNAT's storage-pool interface cannot return an error status.
            -- Raise only AFTER releasing the mutex. Fallible callers use
            -- tryAllocate directly, never an exception as resource control flow.
            raise OutOfMemoryException with "Slab is empty";
        end if;
    end Allocate;


    ---------------------------------------------------------------------------
    -- Deallocate - inserts object at front of free list
    ---------------------------------------------------------------------------
    procedure Deallocate
        (pool       : in out Slab;
         addr       : in System.Address;
         ignore_1   : in System.Storage_Elements.Storage_Count := 0;
         ignore_2   : in System.Storage_Elements.Storage_Count := 0)
    with
        SPARK_Mode => Off -- lock-protected in-band free-list overlays
    is
    begin

        if not pool.initialized then
            raise NotInitializedException with "Deallocate: Slab not initialized with call to setup";
        end if;

        Spinlocks.enterCriticalSection (pool.mutex);

        insertFreeNodeLocked (pool, addr);

        Spinlocks.exitCriticalSection (pool.mutex);
    end Deallocate;


    ---------------------------------------------------------------------------
    -- Storage_Size - used to return the 'Storage_Size attribute of an access
    --  type stored in this pool.
    ---------------------------------------------------------------------------
    function Storage_Size (pool : in Slab)
        return System.Storage_Elements.Storage_Count with
        SPARK_Mode => On
    is
    begin
        if not pool.initialized then
            raise NotInitializedException with "Storage_Size: Slab not initialized with call to setup";
        end if;
        
        return pool.paddedSize;
    end Storage_Size;

    procedure Export_Slab (pool : in Slab; Snap : out Hot_Swap_Slab)
      with SPARK_Mode => Off
    is
        use type System.Address;
        Head : constant System.Address := pool.freeList'Address;
    begin
        Snap.Num_Free    := pool.numFree;
        Snap.Block_Order := pool.blockOrder;
        Snap.Blocks      := pool.blocks;
        Snap.Num_Blocks  := pool.numBlocks;
        Snap.Obj_Size    := pool.objSize;
        Snap.Alignment   := pool.alignment;
        Snap.Padded_Size := pool.paddedSize;
        Snap.Initialized := pool.initialized;
        if not pool.initialized or else pool.numFree = 0 or else pool.freeList.next = Head then
            Snap.First_Free := System.Null_Address;
            Snap.Last_Free  := System.Null_Address;
        else
            Snap.First_Free := pool.freeList.next;
            Snap.Last_Free  := pool.freeList.prev;
        end if;
    end Export_Slab;

    procedure Adopt_Slab (pool : in out Slab; Snap : in Hot_Swap_Slab)
      with SPARK_Mode => Off
    is
        use type System.Address;
        Head : constant System.Address := pool.freeList'Address;
    begin
        Spinlocks.Initialize (pool.mutex);
        pool.numFree     := Snap.Num_Free;
        pool.blockOrder  := Snap.Block_Order;
        pool.blocks      := Snap.Blocks;
        pool.numBlocks   := Snap.Num_Blocks;
        pool.objSize     := Snap.Obj_Size;
        pool.alignment   := Snap.Alignment;
        pool.paddedSize  := Snap.Padded_Size;
        pool.initialized := Snap.Initialized;
        if not Snap.Initialized or else Snap.Num_Free = 0
          or else Snap.First_Free = System.Null_Address
        then
            pool.freeList.next := Head;
            pool.freeList.prev := Head;
        else
            pool.freeList.next := Snap.First_Free;
            pool.freeList.prev := Snap.Last_Free;
            declare
                First_Node : FreeNode with Import, Address => Snap.First_Free;
                Last_Node  : FreeNode with Import, Address => Snap.Last_Free;
            begin
                First_Node.prev := Head;
                Last_Node.next  := Head;
            end;
        end if;
    end Adopt_Slab;

end SlabAllocator;
