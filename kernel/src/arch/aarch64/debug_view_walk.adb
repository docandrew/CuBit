pragma Ada_2022;

package body Debug_View_Walk with SPARK_Mode is
   function Walk (Root, Address, Physical_Last : Unsigned_64) return Result is
      Table_Frame : Unsigned_64 := Root;
      Word, Frame : Unsigned_64;
   begin
      if Address >= User_Limit or else not RAM_Page (Root, Physical_Last) then
         return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
      end if;
      for L in Level loop
         pragma Loop_Invariant (RAM_Page (Table_Frame, Physical_Last));
         declare
            Shift : constant Natural :=
              (case L is when P4_Level => 39, when P3_Level => 30,
                         when P2_Level => 21, when P1_Level => 12);
            Index : constant Table_Index := Natural (Shift_Right (Address, Shift) and 511);
         begin
            Read_Entry (Table_Frame, Index, Word);
         end;
         if L in P4_Level | P3_Level then
            --  L0 and L1 must be Table descriptors permitting EL0 access.
            --  1 GiB blocks at L1 are refused.
            if (Word and Table_Req) /= Table_Req
              or else (Word and APTable_NoUser_Bit) /= 0
            then
               return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
            end if;
         elsif L = P2_Level then
            if (Word and Valid_Bit) = 0 then
               return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
            elsif (Word and Table_Or_Page_Bit) = 0 then
               --  L2 2 MiB block leaf.
               if (Word and Leaf_Req) /= Leaf_Req then
                  return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
               elsif not Write_Back (Word, True) then
                  return (Frame => 0, Kind => Not_Write_Back, Leaf => 0, Large => False);
               end if;
               Frame := Leaf_Frame (Word, Address, True);
               if not RAM_Page (Frame, Physical_Last) then
                  return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
               end if;
               return (Frame => Frame, Kind => Viewable, Leaf => Word, Large => True);
            elsif (Word and APTable_NoUser_Bit) /= 0 then
               return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
            end if;
         else
            --  L3 4 KiB page leaf: Valid + Table_Or_Page (bits [1:0]=2#11#).
            if (Word and (Leaf_Req or Table_Or_Page_Bit)) /= (Leaf_Req or Table_Or_Page_Bit) then
               return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
            elsif not Write_Back (Word, False) then
               return (Frame => 0, Kind => Not_Write_Back, Leaf => 0, Large => False);
            end if;
            Frame := Leaf_Frame (Word, Address, False);
            if not RAM_Page (Frame, Physical_Last) then
               return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
            end if;
            return (Frame => Frame, Kind => Viewable, Leaf => Word, Large => False);
         end if;
         Frame := Word and Frame_Mask;
         if not RAM_Page (Frame, Physical_Last) then
            return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
         end if;
         Table_Frame := Frame;
      end loop;
      return (Frame => 0, Kind => Unmapped, Leaf => 0, Large => False);
   end Walk;
end Debug_View_Walk;
