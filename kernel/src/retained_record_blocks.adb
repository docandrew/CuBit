pragma Ada_2022;
package body Retained_Record_Blocks with SPARK_Mode => Off is
   use System.Storage_Elements;
   use type System.Address;
   use type Pointers.Object_Pointer;

   function Find (Storage : Store; Index : Slot) return Element_Access is
      Page : constant Pointers.Object_Pointer :=
        Storage.Blocks (Index / Records_Per_Block);
   begin
      if Page = null then return null; end if;
      return Page.all (Index mod Records_Per_Block)'Unchecked_Access;
   end Find;

   function Allocated_Blocks (Storage : Store) return Natural is (Storage.Count);

   procedure Ensure
     (Storage : in out Store; Index : Slot; Initial : Element;
      Block_Limit : Natural; Value : out Element_Access;
      Result : out Allocation_Result)
   is
      Bytes : constant Storage_Count := Block'Object_Size / System.Storage_Unit;
      Address : System.Address;
      Page : Pointers.Object_Pointer;
   begin
      Value := Find (Storage, Index);
      if Value /= null then Result := Existing; return; end if;
      if Storage.Count >= Block_Limit then Result := At_Quota; return; end if;
      Address := Allocate (Bytes, Block'Alignment);
      if Address = System.Null_Address then
         Result := Out_Of_Memory;
         return;
      end if;
      if To_Integer (Address) mod Integer_Address (Block'Alignment) /= 0
        or else To_Integer (Address) > Integer_Address'Last -
          Integer_Address (Bytes - 1)
      then
         -- Do not dereference or free an invalid allocator response.
         Result := Invalid_Backing;
         return;
      end if;
      Page := Pointers.To_Pointer (Address);
      -- Initialize in place: a whole-block aggregate can materialize a page-
      -- sized temporary on the small kernel stack before copying it out.
      for I in Page.all'Range loop
         Page.all (I) := Initial;
      end loop;
      Storage.Blocks (Index / Records_Per_Block) := Page;
      Storage.Count := Storage.Count + 1;
      Value := Find (Storage, Index);
      Result := Added;
   end Ensure;

   procedure Next_Present
     (Storage : Store; From : Slot; Index : out Slot; Found : out Boolean)
   is
   begin
      Index := From;
      Found := False;
      for B in From / Records_Per_Block .. Storage.Blocks'Last loop
         if Storage.Blocks (B) /= null then
            Index := Natural'Max (From, B * Records_Per_Block);
            Found := True;
            return;
         end if;
      end loop;
   end Next_Present;

   type Addr_Dir is array (0 .. Maximum_Blocks - 1) of System.Address;
   type Store_Wire is record
      Addrs : Addr_Dir;
      Count : Natural;
   end record;

   function Hot_Swap_State_Bytes return Interfaces.Unsigned_64 is
     (Interfaces.Unsigned_64 (Store_Wire'Size / System.Storage_Unit));

   procedure Export_Hot_Swap_State
     (Storage   : Store;
      Dest      : System.Address;
      Max_Bytes : Interfaces.Unsigned_64;
      Written   : out Interfaces.Unsigned_64)
   is
      use type Interfaces.Unsigned_64;
      Need : constant Interfaces.Unsigned_64 := Hot_Swap_State_Bytes;
   begin
      Written := 0;
      if Dest = System.Null_Address or else Max_Bytes < Need then
         return;
      end if;
      declare
         Wire : Store_Wire with Import, Address => Dest;
      begin
         for B in Storage.Blocks'Range loop
            Wire.Addrs (B) :=
              (if Storage.Blocks (B) = null then System.Null_Address
               else Pointers.To_Address (Storage.Blocks (B)));
         end loop;
         Wire.Count := Storage.Count;
      end;
      Written := Need;
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State
     (Storage : in out Store;
      Src     : System.Address;
      Bytes   : Interfaces.Unsigned_64;
      OK      : out Boolean)
   is
      use type Interfaces.Unsigned_64;
   begin
      OK := False;
      if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
         return;
      end if;
      declare
         Wire : Store_Wire with Import, Address => Src;
      begin
         for B in Storage.Blocks'Range loop
            Storage.Blocks (B) :=
              (if Wire.Addrs (B) = System.Null_Address then null
               else Pointers.To_Pointer (Wire.Addrs (B)));
         end loop;
         Storage.Count := Wire.Count;
      end;
      OK := True;
   end Adopt_Hot_Swap_State;
end Retained_Record_Blocks;
