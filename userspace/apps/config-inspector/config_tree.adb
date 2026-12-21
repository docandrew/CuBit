package body Config_Tree is
   function Key (Item : Model; ID : Node_ID) return String is
     (if ID in 1 .. Item.Count then Item.Nodes (ID).Path (1 .. Item.Nodes (ID).Length) else "");
   function Label (Item : Model; ID : Node_ID) return String is
     (if ID = 1 then "Machine"
      elsif ID in 2 .. Item.Count then
         Item.Nodes (ID).Path (Item.Nodes (ID).Label_First .. Item.Nodes (ID).Length)
      else "");
   function Find (Item : Model; Path : String) return Node_ID is
   begin
      for I in 1 .. Item.Count loop
         if Key (Item, I) = Path then return I; end if;
      end loop;
      return 0;
   end Find;
   procedure Begin_Load (Previous : Model; Draft : out Model) is
   begin
      Draft := (others => <>);
      Draft.Nodes (1).Expanded := Previous.Nodes (1).Expanded;
   end Begin_Load;

   procedure Append_Names
     (Previous : Model; Draft : in out Model; Names : String; Success : out Boolean)
   is
      Name : String (1 .. 128) := [others => ' '];
      Length : Name_Length := 0;
      Valid : Boolean := True;
      procedure Add_Key is
         Parent : Node_ID := 1;
         Child, Tail, Old_Node : Node_ID;
         First : Positive := 1;
      begin
         if Length = 0 then Valid := False; return; end if;
         for Last in 1 .. Length loop
            if Last = Length or else Name (Last + 1) = '.' then
               if Name (Last) = '.' then Valid := False; return; end if;
               Child := Find (Draft, Name (1 .. Last));
               if Child = 0 then
                  if Draft.Count = Maximum_Nodes then Valid := False; return; end if;
                  Draft.Count := Draft.Count + 1;
                  Child := Draft.Count;
                  Draft.Nodes (Child).Path (1 .. Last) := Name (1 .. Last);
                  Draft.Nodes (Child).Length := Last;
                  Draft.Nodes (Child).Label_First := First;
                  Draft.Nodes (Child).Parent := Parent;
                  Draft.Nodes (Child).Depth := Draft.Nodes (Parent).Depth + 1;
                  Old_Node := Find (Previous, Name (1 .. Last));
                  Draft.Nodes (Child).Expanded :=
                    (if Old_Node /= 0 then Previous.Nodes (Old_Node).Expanded else True);
                  if Draft.Nodes (Parent).Child = 0 then
                     Draft.Nodes (Parent).Child := Child;
                  else
                     Tail := Draft.Nodes (Parent).Child;
                     while Draft.Nodes (Tail).Next /= 0 loop Tail := Draft.Nodes (Tail).Next; end loop;
                     Draft.Nodes (Tail).Next := Child;
                  end if;
               end if;
               Parent := Child;
               First := Last + 2;
            end if;
         end loop;
         Draft.Nodes (Parent).Has_Value := True;
      end Add_Key;
   begin
      Success := False;
      for Ch of Names loop
         if Ch = ASCII.LF then
            Add_Key;
            if not Valid then return; end if;
            Length := 0;
         elsif Length = Name'Length or else Ch < ' ' or else Ch > '~' then
            return;
         else
            Length := Length + 1;
            Name (Length) := Ch;
            if Ch = '.' and then (Length = 1 or else Name (Length - 1) = '.') then return; end if;
         end if;
      end loop;
      if Length /= 0 then Add_Key; end if;
      if not Valid then return; end if;
      Success := True;
   end Append_Names;

   procedure Commit_Load (Item : in out Model; Draft : Model) is
   begin
      Item := Draft;
   end Commit_Load;

   procedure Load (Item : in out Model; Names : String; Success : out Boolean) is
      Candidate : Model;
   begin
      Begin_Load (Item, Candidate);
      Append_Names (Item, Candidate, Names, Success);
      if Success then
         Commit_Load (Item, Candidate);
      end if;
   end Load;
   function Visible (Item : Model) return Rows is
      Result : Rows;
      ID : Node_ID := 1;
   begin
      while ID /= 0 loop
         Result.Count := Result.Count + 1;
         Result.IDs (Result.Count) := ID;
         if Item.Nodes (ID).Expanded and Item.Nodes (ID).Child /= 0 then
            ID := Item.Nodes (ID).Child;
         else
            while ID /= 0 and then Item.Nodes (ID).Next = 0 loop ID := Item.Nodes (ID).Parent; end loop;
            if ID /= 0 then ID := Item.Nodes (ID).Next; end if;
         end if;
      end loop;
      return Result;
   end Visible;

   function Contains_CI (Haystack, Needle : String) return Boolean is
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Low (Haystack (Start + J)) /= Low (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Visible_Filtered (Item : Model; Query : String) return Rows is
      Keep   : array (1 .. Maximum_Nodes) of Boolean := [others => False];
      Result : Rows;
      ID     : Node_ID := 1;
   begin
      if Query'Length = 0 then
         return Visible (Item);
      end if;
      for N in 2 .. Item.Count loop
         if Contains_CI (Key (Item, N), Query) then
            declare
               Walk : Node_ID := N;
            begin
               while Walk in 1 .. Item.Count and then not Keep (Walk) loop
                  Keep (Walk) := True;
                  Walk := Item.Nodes (Walk).Parent;
               end loop;
            end;
         end if;
      end loop;
      if not Keep (1) then
         return Result;
      end if;
      while ID /= 0 loop
         if Keep (ID) then
            Result.Count := Result.Count + 1;
            Result.IDs (Result.Count) := ID;
         end if;
         if Keep (ID) and then Item.Nodes (ID).Child /= 0 then
            ID := Item.Nodes (ID).Child;
         else
            while ID /= 0 and then Item.Nodes (ID).Next = 0 loop ID := Item.Nodes (ID).Parent; end loop;
            if ID /= 0 then ID := Item.Nodes (ID).Next; end if;
         end if;
      end loop;
      return Result;
   end Visible_Filtered;

   function Child_Count (Item : Model; ID : Node_ID) return Natural is
      Count : Natural := 0;
      Walk  : Node_ID;
   begin
      if ID not in 1 .. Item.Count then
         return 0;
      end if;
      Walk := Item.Nodes (ID).Child;
      while Walk in 1 .. Item.Count loop
         Count := Count + 1;
         Walk := Item.Nodes (Walk).Next;
      end loop;
      return Count;
   end Child_Count;

   function Leaf_Count (Item : Model; ID : Node_ID) return Natural is
      Count : Natural := 0;
   begin
      if ID not in 1 .. Item.Count then
         return 0;
      end if;
      for N in 1 .. Item.Count loop
         if Item.Nodes (N).Has_Value then
            declare
               Walk : Node_ID := N;
            begin
               while Walk in 1 .. Item.Count loop
                  if Walk = ID then
                     Count := Count + 1;
                     exit;
                  end if;
                  Walk := Item.Nodes (Walk).Parent;
               end loop;
            end;
         end if;
      end loop;
      return Count;
   end Leaf_Count;
end Config_Tree;
