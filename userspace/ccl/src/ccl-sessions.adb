with CCL.Evaluation;
with CCL.Diagnostics;
with CCL.Types;

package body CCL.Sessions with SPARK_Mode is
   use type CCL.Language.Interpretation_Status;
   use type CCL.Language.Diagnostic_Code;
   use type CCL.VM.Value_Kind;
   use type CCL.VM.List_Result_Count;
   use type CCL.Language.Views.Conversion_Status;

   function Slot (First : History_Index; Offset : History_Count) return History_Index is
     (1 + (First - 1 + Offset) mod Maximum_History);

   procedure Initialize (Item : out Session) is
   begin
      Item := (others => <>);
      CCL.Catalog.Initialize (Item.Catalog);
   end Initialize;

   procedure Initialize
     (Item : out Session; Visible_Interfaces : CCL.Catalog.Interface_Catalog) is
   begin
      Item := (Catalog => Visible_Interfaces, others => <>);
   end Initialize;

   procedure Replace_Catalog
     (Item : in out Session; Visible_Interfaces : CCL.Catalog.Interface_Catalog) is
   begin
      Item.Catalog := Visible_Interfaces;
   end Replace_Catalog;

   procedure Clear_History (Item : in out Session) is
   begin
      Item.Entries := [others => <>];
      Item.Cell_Values := [others => <>];
      Item.Count := 0;
      Item.Oldest := 1;
      Item.Next_Cell_ID := 1;
      Item.Last_Good_Cell := No_Cell;
      Item.Undo_Depth := 0;
      Item.Pending_Replace := (others => <>);
   end Clear_History;

   function Length (Item : Session) return History_Count is (Item.Count);

   procedure Complete
     (Item : Session; Prefix : String;
      Matches : out CCL.Catalog.Completion.Match_List) is
   begin
      CCL.Catalog.Completion.Find (Item.Catalog, Prefix, Matches);
   end Complete;

   procedure Complete_At
     (Item : Session; Before : String; After_Caret : Character;
      Result : out CCL.Completions.Result) is
   begin
      CCL.Completions.Complete (Item.Catalog, Before, After_Caret, Result);
   end Complete_At;

   procedure Describe
     (Item : Session; Name : String;
      Operation : out CCL.Catalog.Resolved_Operation; Found : out Boolean) is
   begin
      CCL.Catalog.Resolve (Item.Catalog, Name, Operation, Found);
   end Describe;

   procedure Recall
     (Item : Session; Index : History_Index; Entry_Value : out Submission;
      Found : out Boolean) is
   begin
      Found := Index <= Item.Count;
      Entry_Value := (others => <>);
      if Found then Entry_Value := Item.Entries (Slot (Item.Oldest, Index - 1)); end if;
   end Recall;

   function Is_Blank (C : Character) return Boolean is
     (C in ' ' | ASCII.HT | ASCII.LF | ASCII.CR);
   function Is_Name_Char (C : Character) return Boolean is
     (not Is_Blank (C) and then C not in '(' | ')' | '[' | ']' | '"' | '#');

   function Trimmed_Nat (N : Natural) return String is
      Img : constant String := Natural'Image (N);
   begin
      return (if Img'Length > 0 and then Img (Img'First) = ' '
              then Img (Img'First + 1 .. Img'Last) else Img);
   end Trimmed_Nat;

   function Valid_Alias (Name : String) return Boolean is
   begin
      if Name'Length = 0 or else Name'Length > CCL.Language.MAX_NAME_LENGTH then
         return False;
      end if;
      if Name (Name'First) not in 'a' .. 'z' | 'A' .. 'Z' then
         return False;
      end if;
      for C of Name loop
         if C not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '?' then
            return False;
         end if;
      end loop;
      return Name not in "true" | "false";
   end Valid_Alias;

   function Latest_Cell_ID (Item : Session) return Cell_Number is (Item.Last_Good_Cell);

   function Index_Of_Cell (Item : Session; ID : Positive) return History_Count is
   begin
      for I in 1 .. Item.Count loop
         declare
            E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
         begin
            if E.Cell_ID = ID and then not E.Deleted then
               return I;
            end if;
         end;
      end loop;
      return 0;
   end Index_Of_Cell;

   function Has_Dependency (Entry_Value : Submission; Upstream_ID : Positive) return Boolean is
   begin
      for D in 1 .. Entry_Value.Dep_Count loop
         if Entry_Value.Deps (D) = Upstream_ID then
            return True;
         end if;
      end loop;
      return False;
   end Has_Dependency;

   function Find_Cell_By_Alias (Item : Session; Name : String) return Cell_Number is
   begin
      if Name'Length = 0 then
         return No_Cell;
      end if;
      for I in reverse 1 .. Item.Count loop
         declare
            E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
         begin
            if E.Cell_ID /= No_Cell and then not E.Deleted and then E.Alias_Length = Name'Length and then
              E.Alias (1 .. E.Alias_Length) = Name
            then
               return E.Cell_ID;
            end if;
         end;
      end loop;
      return No_Cell;
   end Find_Cell_By_Alias;

   procedure Parse_Cell_Ref (Token : String; ID : out Cell_Number; OK : out Boolean) is
      Acc : Natural := 0;
   begin
      ID := No_Cell;
      OK := False;
      if Token'Length < 2 or else Token (Token'First) /= '%' then
         return;
      end if;
      for I in Token'First + 1 .. Token'Last loop
         if Token (I) not in '0' .. '9' then
            return;
         end if;
         if Acc > (Natural'Last - 9) / 10 then
            return;
         end if;
         Acc := Acc * 10 + (Character'Pos (Token (I)) - Character'Pos ('0'));
      end loop;
      if Acc > 0 then
         ID := Acc;
         OK := True;
      end if;
   end Parse_Cell_Ref;

   --  Replace standalone `%` tokens (outside strings/comments) with `%<Last_Good_Cell>`
   --  so every cell reference becomes a permanent concrete DAG edge.
   function Resolve_Latest_Ref (Item : Session; Source : String) return String is
   begin
      if Item.Last_Good_Cell = No_Cell or else Source'Length = 0
        or else Source'Length > CCL.Language.DEFAULT_SOURCE_ROOM
      then
         return Source;
      end if;
      declare
         Ref : constant String := "%" & Trimmed_Nat (Item.Last_Good_Cell);
         Buf : String (1 .. CCL.Language.DEFAULT_SOURCE_ROOM) := [others => ' '];
         Len : Natural := 0;
         I : Natural := Source'First;
         In_String : Boolean := False;
         procedure Put (Text : String) is
         begin
            if Len + Text'Length <= Buf'Last then
               Buf (Len + 1 .. Len + Text'Length) := Text;
               Len := Len + Text'Length;
            end if;
         end Put;
      begin
         while I <= Source'Last loop
            if In_String then
               if Source (I) = '\' and then I < Source'Last then
                  Put (Source (I .. I + 1));
                  I := I + 2;
               else
                  Put ([1 => Source (I)]);
                  if Source (I) = '"' then
                     In_String := False;
                  end if;
                  I := I + 1;
               end if;
            elsif Source (I) = '"' then
               In_String := True;
               Put ("""");
               I := I + 1;
            elsif Source (I) = '#' then
               while I <= Source'Last and then Source (I) /= ASCII.LF loop
                  Put ([1 => Source (I)]);
                  I := I + 1;
               end loop;
            elsif Source (I) = '%'
              and then (I = Source'First or else not Is_Name_Char (Source (I - 1)))
              and then (I = Source'Last or else not Is_Name_Char (Source (I + 1)))
            then
               Put (Ref);
               I := I + 1;
            else
               Put ([1 => Source (I)]);
               I := I + 1;
            end if;
         end loop;
         return Buf (1 .. Len);
      end;
   end Resolve_Latest_Ref;

   --  Scan canonical CCL source to extract upstream cell dependencies (%N and
   --  aliases), effectfulness (from catalog authority class), and root OS watch
   --  target (fs.list/fs.read path, logs.recent, proc.list, streams).
   procedure Analyze_Source
     (Item         : Session;
      Text         : String;
      Deps         : out Cell_Dep_Array;
      Dep_Count    : out Cell_Dep_Count;
      Effectful    : out Boolean;
      Watch        : out Watch_Kind;
      Watch_Target : out String;
      Watch_Length : out Natural;
      Exclude_ID   : Cell_Number := No_Cell)
   is
      use type CCL.VM.Authority_Class;
      I : Natural := Text'First;
      In_String : Boolean := False;
      FS_Strings_Left : Natural := 0;
      FS_First_Buf : String (1 .. Maximum_Watch_Target) := [others => ' '];
      FS_First_Len : Natural := 0;
      procedure Add_Dep (ID : Positive) is
      begin
         if ID = Exclude_ID then
            return;
         end if;
         for K in 1 .. Dep_Count loop
            if Deps (K) = ID then
               return;
            end if;
         end loop;
         if Dep_Count < Maximum_Cell_Dependencies then
            Dep_Count := Dep_Count + 1;
            Deps (Dep_Count) := ID;
         end if;
      end Add_Dep;
      procedure Set_Watch (Kind : Watch_Kind; Target : String := "") is
         Take : constant Natural := Natural'Min (Target'Length, Watch_Target'Length);
      begin
         if Watch = No_Watch or else (Kind = Watch_FS_Path and then Target'Length > 0) then
            Watch := Kind;
            Watch_Target := [others => ' '];
            Watch_Length := Take;
            if Take > 0 then
               Watch_Target (Watch_Target'First .. Watch_Target'First + Take - 1) :=
                 Target (Target'First .. Target'First + Take - 1);
            end if;
         end if;
      end Set_Watch;
   begin
      Deps := [others => 1];
      Dep_Count := 0;
      Effectful := False;
      Watch := No_Watch;
      Watch_Target := [others => ' '];
      Watch_Length := 0;

      while I <= Text'Last loop
         if In_String then
            declare
               Str_First : constant Natural := I;
               Str_Last  : Natural := I - 1;
            begin
               while I <= Text'Last loop
                  if Text (I) = '\' and then I < Text'Last then
                     I := I + 2;
                  elsif Text (I) = '"' then
                     Str_Last := I - 1;
                     In_String := False;
                     I := I + 1;
                     exit;
                  else
                     I := I + 1;
                  end if;
               end loop;
               if FS_Strings_Left = 2 then
                  if Str_Last >= Str_First then
                     FS_First_Len := Natural'Min (Str_Last - Str_First + 1, FS_First_Buf'Length);
                     FS_First_Buf (1 .. FS_First_Len) := Text (Str_First .. Str_First + FS_First_Len - 1);
                     Set_Watch (Watch_FS_Path, FS_First_Buf (1 .. FS_First_Len));
                  end if;
                  FS_Strings_Left := 1;
               elsif FS_Strings_Left = 1 then
                  if Str_Last >= Str_First and then FS_First_Len > 0 then
                     declare
                        Joined_P : constant String :=
                          FS_First_Buf (1 .. FS_First_Len) & "/" & Text (Str_First .. Str_Last);
                     begin
                        Set_Watch (Watch_FS_Path, Joined_P);
                     end;
                  end if;
                  FS_Strings_Left := 0;
               end if;
            end;
         elsif Text (I) = '"' then
            In_String := True;
            I := I + 1;
         elsif Text (I) = '#' then
            while I <= Text'Last and then Text (I) /= ASCII.LF loop
               I := I + 1;
            end loop;
         elsif Is_Name_Char (Text (I)) then
            declare
               Tok_First : constant Natural := I;
               Tok_Last  : Natural;
               Parsed_ID : Cell_Number;
               Is_Ref    : Boolean;
               Alias_ID  : Cell_Number;
               Op        : CCL.Catalog.Resolved_Operation;
               Op_Found  : Boolean;
            begin
               while I <= Text'Last and then Is_Name_Char (Text (I)) loop
                  I := I + 1;
               end loop;
               Tok_Last := I - 1;
               declare
                  Tok : constant String := Text (Tok_First .. Tok_Last);
               begin
                  Parse_Cell_Ref (Tok, Parsed_ID, Is_Ref);
                  if Is_Ref then
                     Add_Dep (Parsed_ID);
                  else
                     Alias_ID := Find_Cell_By_Alias (Item, Tok);
                     if Alias_ID /= No_Cell then
                        Add_Dep (Alias_ID);
                     end if;
                     CCL.Catalog.Resolve (Item.Catalog, Tok, Op, Op_Found);
                     if Op_Found then
                        if Op.Import.Authority not in
                          CCL.VM.No_Authority | CCL.VM.Observe_Authority
                        then
                           Effectful := True;
                        end if;
                        if Tok = "fs.list" or else Tok = "fs.read" or else Tok = "fs.info" then
                           FS_Strings_Left := 2;
                           FS_First_Len := 0;
                           Set_Watch (Watch_FS_Path, "");
                        elsif Tok = "logs.recent" then
                           Set_Watch (Watch_Logs, "");
                        elsif Tok = "proc.list" or else Tok = "authority.zones"
                          or else Tok = "authority.self" or else Tok = "authority.of"
                        then
                           Set_Watch (Watch_Processes, "");
                        end if;
                     elsif Tok = "stream" or else Tok = "window" or else Tok = "latest" then
                        Set_Watch (Watch_Stream, "");
                     end if;
                  end if;
               end;
            end;
         else
            I := I + 1;
         end if;
      end loop;
   end Analyze_Source;

   procedure Record_Submission
     (Item         : in out Session;
      Source       : String;
      Fuel         : Fuel_Budget;
      Outcome      : CCL.Language.Interpretation_Result;
      Assign_Cell  : Boolean := True;
      Alias_Name   : String := "";
      Deps         : Cell_Dep_Array := [others => 1];
      Dep_Count    : Cell_Dep_Count := 0;
      Effectful    : Boolean := False;
      Watch        : Watch_Kind := No_Watch;
      Watch_Target : String := "")
   is
      Value : Submission;
      Target : History_Index;
      W_Take : constant Natural := Natural'Min (Watch_Target'Length, Value.Watch_Target'Length);
      A_Take : constant Natural := Natural'Min (Alias_Name'Length, Value.Alias'Length);
   begin
      if Assign_Cell then
         Value.Cell_ID := Item.Next_Cell_ID;
         if Item.Next_Cell_ID < Positive'Last then
            Item.Next_Cell_ID := Item.Next_Cell_ID + 1;
         end if;
      end if;
      if A_Take > 0 then
         Value.Alias (1 .. A_Take) := Alias_Name (Alias_Name'First .. Alias_Name'First + A_Take - 1);
         Value.Alias_Length := A_Take;
      end if;
      Value.Deps := Deps;
      Value.Dep_Count := Dep_Count;
      Value.Effectful := Effectful;
      Value.Watch := Watch;
      Value.Watch_Length := W_Take;
      if W_Take > 0 then
         Value.Watch_Target (1 .. W_Take) :=
           Watch_Target (Watch_Target'First .. Watch_Target'First + W_Take - 1);
      end if;
      Value.Fuel := Fuel;
      Value.Source_Length := Natural'Min (Source'Length, Value.Source'Length);
      Value.Source_Truncated := Source'Length > Value.Source'Length;
      if Value.Source_Length > 0 then
         Value.Source (1 .. Value.Source_Length) :=
           Source (Source'First .. Source'First + (Value.Source_Length - 1));
      end if;
      Value.Outcome := Outcome;
      Target := Slot (Item.Oldest, Item.Count);
      Item.Entries (Target) := Value;
      Item.Cell_Values (Target) := (ID => Value.Cell_ID, others => <>);
      if Item.Count = Maximum_History then
         Item.Oldest := Slot (Item.Oldest, 1);
      else
         Item.Count := Item.Count + 1;
      end if;
   end Record_Submission;

   --  The program for one entry. Either dialect may be typed (the REPL has no
   --  mode): input starting with '(' is Lisp; anything else is read as BASIC
   --  and converted to canonical Lisp. If it does not read as BASIC it is
   --  evaluated as typed, so atoms (the same in both) and Lisp diagnostics
   --  still work.
   ---------------------------------------------------------------------------
   --  Session environment: kept definitions and values (see the spec).
   ---------------------------------------------------------------------------

   procedure Reset_Environment (Item : in out Session) is
   begin
      Item.Definitions := [others => ' '];
      Item.Definitions_Length := 0;
      Item.Definition_Count := 0;
      Item.Values := [others => <>];
      Item.Value_Count := 0;
      Item.Cell_Values := [others => <>];
      Item.Last_Good_Cell := No_Cell;
   end Reset_Environment;

   function Kept_Definitions (Item : Session) return Natural is (Item.Definition_Count);

   function Definitions_Source (Item : Session) return String is
     (Item.Definitions (1 .. Item.Definitions_Length));
   function Kept_Values (Item : Session) return Natural is (Item.Value_Count);
   function Has_Value (Item : Session; Name : String) return Boolean is
     (Name'Length > 0 and then
      ((for some V in 1 .. Item.Value_Count =>
          Item.Values (V).Name_Length = Name'Length and then
          Item.Values (V).Name (1 .. Item.Values (V).Name_Length) = Name)
       or else Find_Cell_By_Alias (Item, Name) /= No_Cell));
   function Holds_Stream (Item : Session; Handle : CCL.Streams.Handle) return Boolean is
     (CCL.Streams."/=" (Handle, CCL.Streams.No_Handle) and then
      ((for some V in 1 .. Item.Value_Count => CCL.Streams."=" (Item.Values (V).Stream, Handle))
       or else
       (for some I in 1 .. Item.Count =>
          CCL.Streams."=" (Item.Cell_Values (Slot (Item.Oldest, I - 1)).Stream, Handle))));

   procedure Alias_Cell
     (Item : in out Session; ID : Positive; Alias : String; OK : out Boolean)
   is
      Idx : constant History_Count := Index_Of_Cell (Item, ID);
   begin
      OK := False;
      if Idx = 0 or else not Valid_Alias (Alias) then
         return;
      end if;
      declare
         S : constant History_Index := Slot (Item.Oldest, Idx - 1);
      begin
         Item.Entries (S).Alias := [others => ' '];
         Item.Entries (S).Alias (1 .. Alias'Length) := Alias;
         Item.Entries (S).Alias_Length := Alias'Length;
         OK := True;
      end;
   end Alias_Cell;

   procedure Freeze_Cell
     (Item      : in out Session;
      Source_ID : Positive;
      Alias     : String := "";
      Outcome   : out CCL.Language.Interpretation_Result;
      Created   : out Boolean)
   is
      Idx : constant History_Count := Index_Of_Cell (Item, Source_ID);
   begin
      Outcome := (others => <>);
      Created := False;
      if Idx = 0 then
         return;
      end if;
      declare
         Src_Slot : constant History_Index := Slot (Item.Oldest, Idx - 1);
         Src_Entry : constant Submission := Item.Entries (Src_Slot);
         Src_Val   : constant Cell_Value := Item.Cell_Values (Src_Slot);
         Clean_Alias : constant String := (if Valid_Alias (Alias) then Alias else "");
         Label : constant String :=
           ":freeze %" & Trimmed_Nat (Source_ID) &
           (if Clean_Alias'Length > 0 then " as " & Clean_Alias else "");
         New_Slot : History_Index;
      begin
         if Src_Entry.Outcome.Status /= CCL.Language.Succeeded
           or else not Src_Entry.Outcome.Has_Value
         then
            return;
         end if;
         Outcome := Src_Entry.Outcome;
         Record_Submission
           (Item, Label, Fuel => 0, Outcome => Outcome,
            Assign_Cell => True,
            Alias_Name => Clean_Alias,
            Deps => [others => 1],
            Dep_Count => 0,
            Effectful => False,
            Watch => No_Watch,
            Watch_Target => "");
         if Item.Count > 0 then
            New_Slot := Slot (Item.Oldest, Item.Count - 1);
            Item.Entries (New_Slot).Frozen_Snapshot := True;
            Item.Cell_Values (New_Slot) :=
              (ID => Item.Entries (New_Slot).Cell_ID,
               Literal => Src_Val.Literal,
               Has_Literal => Src_Val.Has_Literal,
               Stream => Src_Val.Stream);
            Item.Last_Good_Cell := Item.Entries (New_Slot).Cell_ID;
            Created := True;
         end if;
      end;
   end Freeze_Cell;

   procedure Push_Undo (Item : in out Session; Rec : Undo_Record) is
   begin
      if Item.Undo_Depth = Maximum_Undo then
         Item.Undo_Stack (1 .. Maximum_Undo - 1) := Item.Undo_Stack (2 .. Maximum_Undo);
         Item.Undo_Stack (Maximum_Undo) := Rec;
      else
         Item.Undo_Depth := Item.Undo_Depth + 1;
         Item.Undo_Stack (Item.Undo_Depth) := Rec;
      end if;
   end Push_Undo;

   procedure Refresh_Last_Good_Cell (Item : in out Session) is
   begin
      Item.Last_Good_Cell := No_Cell;
      for I in reverse 1 .. Item.Count loop
         declare
            E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
         begin
            if E.Cell_ID /= No_Cell and then not E.Deleted
              and then E.Outcome.Status = CCL.Language.Succeeded
            then
               Item.Last_Good_Cell := E.Cell_ID;
               return;
            end if;
         end;
      end loop;
   end Refresh_Last_Good_Cell;

   procedure Edit_Source
     (Item : in out Session; Index : History_Index; New_Source : String; OK : out Boolean)
   is
   begin
      OK := False;
      if Index > Item.Count or else New_Source'Length = 0 or else
        New_Source'Length > CCL.Language.DEFAULT_SOURCE_ROOM
      then
         return;
      end if;
      declare
         S : constant History_Index := Slot (Item.Oldest, Index - 1);
         E : Submission renames Item.Entries (S);
         Deps : Cell_Dep_Array;
         Dep_Count : Cell_Dep_Count;
         Eff : Boolean;
         W : Watch_Kind;
         WT : String (1 .. Maximum_Watch_Target);
         WL : Natural;
      begin
         if E.Deleted then
            return;
         end if;
         if E.Source_Length > 0 and then E.Source_Length <= 512
           and then E.Source (1 .. E.Source_Length) /= New_Source
         then
            declare
               Rec : Undo_Record := (Kind => Undo_Edit, Cell_ID => E.Cell_ID, Edit_Index => Index, others => <>);
            begin
               Rec.Old_Length := E.Source_Length;
               Rec.Old_Source (1 .. Rec.Old_Length) := E.Source (1 .. Rec.Old_Length);
               Push_Undo (Item, Rec);
            end;
         end if;
         E.Source := [others => ' '];
         E.Source (1 .. New_Source'Length) := New_Source;
         E.Source_Length := New_Source'Length;
         E.Source_Truncated := False;
         Analyze_Source (Item, New_Source, Deps, Dep_Count, Eff, W, WT, WL, Exclude_ID => E.Cell_ID);
         E.Deps := Deps;
         E.Dep_Count := Dep_Count;
         E.Effectful := Eff;
         E.Watch := W;
         E.Watch_Target := WT;
         E.Watch_Length := WL;
         OK := True;
      end;
   end Edit_Source;

   function Is_Cell_Deleted (Item : Session; ID : Positive) return Boolean is
   begin
      for I in 1 .. Item.Count loop
         declare
            E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
         begin
            if E.Cell_ID = ID then
               return E.Deleted;
            end if;
         end;
      end loop;
      return False;
   end Is_Cell_Deleted;

   function Deleted_Dependency (Item : Session; Entry_Value : Submission) return Cell_Number is
      Seen : array (History_Index) of Boolean := [others => False];
      Queue : array (1 .. Maximum_History) of Positive := [others => 1];
      Head : Positive := 1;
      Tail : Natural := 0;
   begin
      for D in 1 .. Entry_Value.Dep_Count loop
         if Is_Cell_Deleted (Item, Entry_Value.Deps (D)) then
            return Entry_Value.Deps (D);
         end if;
         if Tail < Maximum_History then
            Tail := Tail + 1;
            Queue (Tail) := Entry_Value.Deps (D);
         end if;
      end loop;
      while Head <= Tail loop
         declare
            Cur_ID  : constant Positive := Queue (Head);
            Cur_Idx : constant History_Count := Index_Of_Cell (Item, Cur_ID);
         begin
            Head := Head + 1;
            if Cur_Idx in 1 .. Item.Count and then not Seen (Cur_Idx) then
               Seen (Cur_Idx) := True;
               declare
                  CE : Submission renames Item.Entries (Slot (Item.Oldest, Cur_Idx - 1));
               begin
                  for D in 1 .. CE.Dep_Count loop
                     if Is_Cell_Deleted (Item, CE.Deps (D)) then
                        return CE.Deps (D);
                     end if;
                     if Tail < Maximum_History then
                        Tail := Tail + 1;
                        Queue (Tail) := CE.Deps (D);
                     end if;
                  end loop;
               end;
            end if;
         end;
      end loop;
      return No_Cell;
   end Deleted_Dependency;

   procedure Delete_Cell
     (Item          : in out Session;
      Cell_ID       : Positive;
      Cascade       : Boolean := False;
      Deleted_Count : out Natural;
      Orphan_Count  : out Natural)
   is
      Target_Idx : constant History_Count := Index_Of_Cell (Item, Cell_ID);
      Batch      : Positive;
      Marked     : array (History_Index) of Boolean := [others => False];
      Changed    : Boolean := True;
   begin
      Deleted_Count := 0;
      Orphan_Count := 0;
      if Target_Idx = 0 then
         return;
      end if;
      Batch := Item.Next_Delete_Batch;
      Item.Next_Delete_Batch := (if Item.Next_Delete_Batch = Positive'Last then 1 else Item.Next_Delete_Batch + 1);
      Marked (Target_Idx) := True;

      if Cascade then
         while Changed loop
            Changed := False;
            for I in 1 .. Item.Count loop
               if not Marked (I) then
                  declare
                     E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
                  begin
                     if E.Cell_ID /= No_Cell and then not E.Deleted then
                        for D in 1 .. E.Dep_Count loop
                           for U in 1 .. Item.Count loop
                              if Marked (U)
                                and then Item.Entries (Slot (Item.Oldest, U - 1)).Cell_ID = E.Deps (D)
                              then
                                 Marked (I) := True;
                                 Changed := True;
                                 exit;
                              end if;
                           end loop;
                           exit when Marked (I);
                        end loop;
                     end if;
                  end;
               end if;
            end loop;
         end loop;
      end if;

      for I in 1 .. Item.Count loop
         if Marked (I) then
            declare
               S : constant History_Index := Slot (Item.Oldest, I - 1);
            begin
               Item.Entries (S).Deleted := True;
               Item.Entries (S).Delete_Batch := Batch;
               Deleted_Count := Deleted_Count + 1;
            end;
         end if;
      end loop;

      if not Cascade then
         for I in 1 .. Item.Count loop
            declare
               E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
            begin
               if E.Cell_ID /= No_Cell and then not E.Deleted and then Has_Dependency (E, Cell_ID) then
                  Orphan_Count := Orphan_Count + 1;
               end if;
            end;
         end loop;
      end if;

      Push_Undo
        (Item, (Kind => Undo_Delete, Batch_ID => Batch, Cell_ID => Cell_ID,
                Count => Deleted_Count, others => <>));
      Refresh_Last_Good_Cell (Item);
   end Delete_Cell;

   function Can_Undo (Item : Session) return Boolean is (Item.Undo_Depth > 0);

   procedure Undo
     (Item         : in out Session;
      Undone       : out Boolean;
      Summary      : out String;
      Summary_Len  : out Natural)
   is
      procedure Put (S : String) is
      begin
         Summary := [others => ' '];
         Summary_Len := Natural'Min (S'Length, Summary'Length);
         if Summary_Len > 0 then
            Summary (Summary'First .. Summary'First + Summary_Len - 1) :=
              S (S'First .. S'First + Summary_Len - 1);
         end if;
      end Put;
   begin
      Undone := False;
      Summary := [others => ' '];
      Summary_Len := 0;
      if Item.Undo_Depth = 0 then
         return;
      end if;
      declare
         Rec : constant Undo_Record := Item.Undo_Stack (Item.Undo_Depth);
      begin
         Item.Undo_Depth := Item.Undo_Depth - 1;
         case Rec.Kind is
            when Undo_Delete =>
               declare
                  Restored : Natural := 0;
               begin
                  for I in 1 .. Item.Count loop
                     declare
                        S : constant History_Index := Slot (Item.Oldest, I - 1);
                     begin
                        if Item.Entries (S).Deleted and then Item.Entries (S).Delete_Batch = Rec.Batch_ID then
                           Item.Entries (S).Deleted := False;
                           Item.Entries (S).Delete_Batch := 0;
                           Restored := Restored + 1;
                        end if;
                     end;
                  end loop;
                  Refresh_Last_Good_Cell (Item);
                  Undone := Restored > 0;
                  if Restored = 1 then
                     Put ("Restored %" & Trimmed_Nat (Rec.Cell_ID));
                  elsif Restored > 1 then
                     Put ("Restored %" & Trimmed_Nat (Rec.Cell_ID) & " and" &
                          Natural'Image (Restored - 1) & " cascaded cell(s)");
                  end if;
               end;
            when Undo_Edit =>
               declare
                  Group_Batch : constant Natural := Rec.Batch_ID;
                  Reverted    : Natural := 0;
                  procedure Revert_One (R : Undo_Record) is
                  begin
                     if R.Edit_Index <= Item.Count and then R.Old_Length > 0 then
                        declare
                           S : constant History_Index := Slot (Item.Oldest, R.Edit_Index - 1);
                           E : Submission renames Item.Entries (S);
                           Deps : Cell_Dep_Array;
                           Dep_Count : Cell_Dep_Count;
                           Eff : Boolean;
                           W : Watch_Kind;
                           WT : String (1 .. Maximum_Watch_Target);
                           WL : Natural;
                        begin
                           E.Source := [others => ' '];
                           E.Source (1 .. R.Old_Length) := R.Old_Source (1 .. R.Old_Length);
                           E.Source_Length := R.Old_Length;
                           E.Source_Truncated := False;
                           Analyze_Source
                             (Item, R.Old_Source (1 .. R.Old_Length),
                              Deps, Dep_Count, Eff, W, WT, WL, Exclude_ID => E.Cell_ID);
                           E.Deps := Deps;
                           E.Dep_Count := Dep_Count;
                           E.Effectful := Eff;
                           E.Watch := W;
                           E.Watch_Target := WT;
                           E.Watch_Length := WL;
                           Reverted := Reverted + 1;
                        end;
                     end if;
                  end Revert_One;
               begin
                  Revert_One (Rec);
                  if Group_Batch > 0 then
                     while Item.Undo_Depth > 0
                       and then Item.Undo_Stack (Item.Undo_Depth).Kind = Undo_Edit
                       and then Item.Undo_Stack (Item.Undo_Depth).Batch_ID = Group_Batch
                     loop
                        declare
                           More : constant Undo_Record := Item.Undo_Stack (Item.Undo_Depth);
                        begin
                           Item.Undo_Depth := Item.Undo_Depth - 1;
                           Revert_One (More);
                        end;
                     end loop;
                  end if;
                  Undone := Reverted > 0;
                  if Group_Batch > 0 and then Reverted > 0 then
                     Put ("Reverted rewire across" & Natural'Image (Reverted) & " cell(s)");
                  elsif Reverted > 0 then
                     Put ("Reverted edit on %" & Trimmed_Nat (Rec.Cell_ID));
                  end if;
               end;
            when Undo_Replace =>
               if Rec.Edit_Index <= Item.Count and then Rec.Old_Length > 0 then
                  declare
                     S : constant History_Index := Slot (Item.Oldest, Rec.Edit_Index - 1);
                     E : Submission renames Item.Entries (S);
                     Deps : Cell_Dep_Array;
                     Dep_Count : Cell_Dep_Count;
                     Eff : Boolean;
                     W : Watch_Kind;
                     WT : String (1 .. Maximum_Watch_Target);
                     WL : Natural;
                  begin
                     E.Source := [others => ' '];
                     E.Source (1 .. Rec.Old_Length) := Rec.Old_Source (1 .. Rec.Old_Length);
                     E.Source_Length := Rec.Old_Length;
                     E.Source_Truncated := False;
                     Analyze_Source
                       (Item, Rec.Old_Source (1 .. Rec.Old_Length),
                        Deps, Dep_Count, Eff, W, WT, WL, Exclude_ID => E.Cell_ID);
                     E.Deps := Deps;
                     E.Dep_Count := Dep_Count;
                     E.Effectful := Eff;
                     E.Watch := W;
                     E.Watch_Target := WT;
                     E.Watch_Length := WL;
                     E.Deleted := Rec.Was_Deleted;
                     E.Delete_Batch := (if Rec.Was_Deleted then Rec.Batch_ID else 0);
                     if Rec.Was_Deleted then
                        Item.Cell_Values (S).Has_Literal := False;
                     end if;
                     Refresh_Last_Good_Cell (Item);
                     Undone := True;
                     Put ("Reverted replacement of %" & Trimmed_Nat (Rec.Cell_ID));
                  end;
               end if;
         end case;
      end;
   end Undo;

   function Index_Of_Any_Cell (Item : Session; ID : Positive) return History_Count is
   begin
      for I in 1 .. Item.Count loop
         if Item.Entries (Slot (Item.Oldest, I - 1)).Cell_ID = ID then
            return I;
         end if;
      end loop;
      return 0;
   end Index_Of_Any_Cell;

   function Depends_Transitively
     (Item : Session; Start_ID : Positive; Target_ID : Positive) return Boolean
   is
      Seen  : array (History_Index) of Boolean := [others => False];
      Queue : array (1 .. Maximum_History) of Positive := [others => 1];
      Head  : Positive := 1;
      Tail  : Natural := 1;
   begin
      Queue (1) := Start_ID;
      while Head <= Tail loop
         declare
            Cur_ID  : constant Positive := Queue (Head);
            Cur_Idx : constant History_Count := Index_Of_Any_Cell (Item, Cur_ID);
         begin
            Head := Head + 1;
            if Cur_Idx in 1 .. Item.Count and then not Seen (Cur_Idx) then
               Seen (Cur_Idx) := True;
               declare
                  CE : Submission renames Item.Entries (Slot (Item.Oldest, Cur_Idx - 1));
               begin
                  for D in 1 .. CE.Dep_Count loop
                     if CE.Deps (D) = Target_ID then
                        return True;
                     end if;
                     if Tail < Maximum_History then
                        Tail := Tail + 1;
                        Queue (Tail) := CE.Deps (D);
                     end if;
                  end loop;
               end;
            end if;
         end;
      end loop;
      return False;
   end Depends_Transitively;

   procedure Put_Message (Text : String; Dst : out String; Len : out Natural) is
   begin
      Dst := [others => ' '];
      Len := Natural'Min (Text'Length, Dst'Length);
      if Len > 0 then
         Dst (Dst'First .. Dst'First + Len - 1) := Text (Text'First .. Text'First + Len - 1);
      end if;
   end Put_Message;

   procedure Begin_Replace
     (Item         : in out Session;
      Cell_ID      : Positive;
      New_Source   : String;
      Target_Index : out History_Count;
      Started      : out Boolean;
      Message      : out String;
      Message_Len  : out Natural)
   is
      Idx : constant History_Count := Index_Of_Any_Cell (Item, Cell_ID);
   begin
      Target_Index := 0;
      Started := False;
      Message := [others => ' '];
      Message_Len := 0;
      if Idx = 0 then
         Put_Message ("Cell %" & Trimmed_Nat (Cell_ID) & " not found", Message, Message_Len);
         return;
      end if;
      if New_Source'Length = 0 or else New_Source'Length > CCL.Language.DEFAULT_SOURCE_ROOM then
         Put_Message ("Replacement expression is empty or too long", Message, Message_Len);
         return;
      end if;
      declare
         S : constant History_Index := Slot (Item.Oldest, Idx - 1);
         E : Submission renames Item.Entries (S);
         Old_T : constant String :=
           (if E.Outcome.Status = CCL.Language.Succeeded and then E.Outcome.Has_Value
            then Result_Type_Image (E.Outcome)
            else "");
         Deps : Cell_Dep_Array;
         Dep_Count : Cell_Dep_Count;
         Eff : Boolean;
         W : Watch_Kind;
         WT : String (1 .. Maximum_Watch_Target);
         WL : Natural;
      begin
         Item.Pending_Replace := (others => <>);
         Item.Pending_Replace.Active := True;
         Item.Pending_Replace.Index := Idx;
         Item.Pending_Replace.Cell_ID := Cell_ID;
         Item.Pending_Replace.Was_Deleted := E.Deleted;
         Item.Pending_Replace.Old_Batch := E.Delete_Batch;
         Item.Pending_Replace.Old_Length := Natural'Min (E.Source_Length, 512);
         if Item.Pending_Replace.Old_Length > 0 then
            Item.Pending_Replace.Old_Source (1 .. Item.Pending_Replace.Old_Length) :=
              E.Source (1 .. Item.Pending_Replace.Old_Length);
         end if;
         Item.Pending_Replace.Old_Type_Len := Natural'Min (Old_T'Length, 96);
         if Item.Pending_Replace.Old_Type_Len > 0 then
            Item.Pending_Replace.Old_Type (1 .. Item.Pending_Replace.Old_Type_Len) :=
              Old_T (Old_T'First .. Old_T'First + Item.Pending_Replace.Old_Type_Len - 1);
         end if;
         Item.Pending_Replace.Old_Outcome := E.Outcome;

         --  Stage the replacement source and check for cycles before evaluation.
         Analyze_Source (Item, New_Source, Deps, Dep_Count, Eff, W, WT, WL, Exclude_ID => Cell_ID);
         for D in 1 .. Dep_Count loop
            if Deps (D) = Cell_ID or else Depends_Transitively (Item, Deps (D), Cell_ID) then
               Item.Pending_Replace := (others => <>);
               Put_Message ("Refused :replace %" & Trimmed_Nat (Cell_ID) & ": would create a dependency cycle",
                            Message, Message_Len);
               return;
            end if;
         end loop;

         E.Deleted := False;
         E.Delete_Batch := 0;
         E.Source := [others => ' '];
         E.Source (1 .. New_Source'Length) := New_Source;
         E.Source_Length := New_Source'Length;
         E.Source_Truncated := False;
         E.Deps := Deps;
         E.Dep_Count := Dep_Count;
         E.Effectful := Eff;
         E.Watch := W;
         E.Watch_Target := WT;
         E.Watch_Length := WL;
         Target_Index := Idx;
         Started := True;
      end;
   end Begin_Replace;

   function Has_Pending_Replace (Item : Session; Index : History_Index) return Boolean is
     (Item.Pending_Replace.Active and then Item.Pending_Replace.Index = Index);

   procedure Store_Cell_Value
     (Item    : in out Session;
      Target  : History_Index;
      Outcome : CCL.Language.Interpretation_Result);

   procedure Finalize_Replace
     (Item        : in out Session;
      Index       : History_Index;
      Outcome     : CCL.Language.Interpretation_Result;
      Accepted    : out Boolean;
      Message     : out String;
      Message_Len : out Natural)
   is
      PR : constant Pending_Replace_State := Item.Pending_Replace;
      S  : constant History_Index := Slot (Item.Oldest, Index - 1);
      E  : Submission renames Item.Entries (S);
      Old_Type : constant String := PR.Old_Type (1 .. PR.Old_Type_Len);
      New_Type : constant String :=
        (if Outcome.Status = CCL.Language.Succeeded and then Outcome.Has_Value
         then Result_Type_Image (Outcome)
         else "");

      procedure Rollback is
         Deps : Cell_Dep_Array;
         Dep_Count : Cell_Dep_Count;
         Eff : Boolean;
         W : Watch_Kind;
         WT : String (1 .. Maximum_Watch_Target);
         WL : Natural;
      begin
         E.Source := [others => ' '];
         if PR.Old_Length > 0 then
            E.Source (1 .. PR.Old_Length) := PR.Old_Source (1 .. PR.Old_Length);
         end if;
         E.Source_Length := PR.Old_Length;
         Analyze_Source (Item, E.Source (1 .. E.Source_Length), Deps, Dep_Count, Eff, W, WT, WL, Exclude_ID => E.Cell_ID);
         E.Deps := Deps;
         E.Dep_Count := Dep_Count;
         E.Effectful := Eff;
         E.Watch := W;
         E.Watch_Target := WT;
         E.Watch_Length := WL;
         E.Deleted := PR.Was_Deleted;
         E.Delete_Batch := PR.Old_Batch;
         E.Outcome := PR.Old_Outcome;
         if PR.Was_Deleted then
            Item.Cell_Values (S).Has_Literal := False;
         else
            Store_Cell_Value (Item, S, PR.Old_Outcome);
         end if;
         Refresh_Last_Good_Cell (Item);
      end Rollback;
   begin
      Accepted := False;
      Message := [others => ' '];
      Message_Len := 0;
      if not PR.Active or else PR.Index /= Index then
         return;
      end if;
      Item.Pending_Replace := (others => <>);

      if Outcome.Status /= CCL.Language.Succeeded or else not Outcome.Has_Value then
         Rollback;
         Put_Message ("Refused :replace %" & Trimmed_Nat (PR.Cell_ID) & ": " & Result_Value_Image (Outcome),
                      Message, Message_Len);
         return;
      end if;

      if Old_Type'Length > 0 and then New_Type /= Old_Type then
         Rollback;
         Put_Message ("Refused :replace %" & Trimmed_Nat (PR.Cell_ID) & ": expected " & Old_Type &
                      ", got " & New_Type, Message, Message_Len);
         return;
      end if;

      declare
         Rec : Undo_Record :=
           (Kind => Undo_Replace, Batch_ID => PR.Old_Batch, Cell_ID => PR.Cell_ID,
            Was_Deleted => PR.Was_Deleted, Edit_Index => Index, others => <>);
      begin
         Rec.Old_Length := PR.Old_Length;
         Rec.Old_Source (1 .. PR.Old_Length) := PR.Old_Source (1 .. PR.Old_Length);
         Push_Undo (Item, Rec);
      end;
      Refresh_Last_Good_Cell (Item);
      Accepted := True;
      Put_Message ("Replaced %" & Trimmed_Nat (PR.Cell_ID) & " (" & New_Type & ") — propagating live",
                   Message, Message_Len);
   end Finalize_Replace;

   function Is_Ident_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '?' | '%');

   procedure Rewrite_Reference
     (Source   : String;
      Old_ID   : Positive;
      Old_Alias : String;
      New_ID   : Positive;
      Result   : out String;
      Length   : out Natural;
      Changed  : out Boolean)
   is
      Old_Tok : constant String := "%" & Trimmed_Nat (Old_ID);
      New_Tok : constant String := "%" & Trimmed_Nat (New_ID);
      Pos     : Integer := Source'First;
      In_Str  : Boolean := False;
      Escaped : Boolean := False;
      In_Cmt  : Boolean := False;

      procedure Emit (S : String) is
      begin
         for Ch of S loop
            if Length < Result'Length then
               Length := Length + 1;
               Result (Result'First + Length - 1) := Ch;
            end if;
         end loop;
      end Emit;

      function Boundary_Before (Idx : Integer) return Boolean is
        (Idx = Source'First or else not Is_Ident_Char (Source (Idx - 1)));
      function Boundary_After (Last_Idx : Integer) return Boolean is
        (Last_Idx >= Source'Last or else not Is_Ident_Char (Source (Last_Idx + 1)));
   begin
      Result := [others => ' '];
      Length := 0;
      Changed := False;
      while Pos <= Source'Last loop
         declare
            C : constant Character := Source (Pos);
         begin
            if In_Cmt then
               Emit ([1 => C]);
               if C = ASCII.LF then In_Cmt := False; end if;
               Pos := Pos + 1;
            elsif In_Str then
               Emit ([1 => C]);
               if Escaped then
                  Escaped := False;
               elsif C = '\' then
                  Escaped := True;
               elsif C = '"' then
                  In_Str := False;
               end if;
               Pos := Pos + 1;
            elsif C = '#' then
               In_Cmt := True;
               Emit ([1 => C]);
               Pos := Pos + 1;
            elsif C = '"' then
               In_Str := True;
               Emit ([1 => C]);
               Pos := Pos + 1;
            elsif Pos + Old_Tok'Length - 1 <= Source'Last
              and then Source (Pos .. Pos + Old_Tok'Length - 1) = Old_Tok
              and then Boundary_Before (Pos)
              and then Boundary_After (Pos + Old_Tok'Length - 1)
            then
               Emit (New_Tok);
               Changed := True;
               Pos := Pos + Old_Tok'Length;
            elsif Old_Alias'Length > 0
              and then Pos + Old_Alias'Length - 1 <= Source'Last
              and then Source (Pos .. Pos + Old_Alias'Length - 1) = Old_Alias
              and then Boundary_Before (Pos)
              and then Boundary_After (Pos + Old_Alias'Length - 1)
            then
               Emit (New_Tok);
               Changed := True;
               Pos := Pos + Old_Alias'Length;
            else
               Emit ([1 => C]);
               Pos := Pos + 1;
            end if;
         end;
      end loop;
   end Rewrite_Reference;

   procedure Rewire_Cell
     (Item          : in out Session;
      Old_ID        : Positive;
      New_ID        : Positive;
      Rewired_Count : out Natural;
      OK            : out Boolean;
      Message       : out String;
      Message_Len   : out Natural)
   is
      Old_Idx : constant History_Count := Index_Of_Any_Cell (Item, Old_ID);
      New_Idx : constant History_Count := Index_Of_Cell (Item, New_ID);
   begin
      Rewired_Count := 0;
      OK := False;
      Message := [others => ' '];
      Message_Len := 0;
      if Old_ID = New_ID then
         Put_Message ("Cannot rewire %" & Trimmed_Nat (Old_ID) & " to itself", Message, Message_Len);
         return;
      end if;
      if Old_Idx = 0 then
         Put_Message ("Source cell %" & Trimmed_Nat (Old_ID) & " not found", Message, Message_Len);
         return;
      end if;
      if New_Idx = 0 then
         Put_Message ("Target cell %" & Trimmed_Nat (New_ID) & " not found (or deleted)", Message, Message_Len);
         return;
      end if;
      if Depends_Transitively (Item, New_ID, Old_ID) then
         Put_Message ("Refused :rewire %" & Trimmed_Nat (Old_ID) & " %" & Trimmed_Nat (New_ID) &
                      ": would create a dependency cycle", Message, Message_Len);
         return;
      end if;
      declare
         Old_E    : Submission renames Item.Entries (Slot (Item.Oldest, Old_Idx - 1));
         New_E    : Submission renames Item.Entries (Slot (Item.Oldest, New_Idx - 1));
         Old_Type : constant String :=
           (if Old_E.Outcome.Status = CCL.Language.Succeeded and then Old_E.Outcome.Has_Value
            then Result_Type_Image (Old_E.Outcome) else "");
         New_Type : constant String :=
           (if New_E.Outcome.Status = CCL.Language.Succeeded and then New_E.Outcome.Has_Value
            then Result_Type_Image (New_E.Outcome) else "");
         Old_Alias : constant String := Old_E.Alias (1 .. Old_E.Alias_Length);
         Batch : Positive;
      begin
         if Old_Type'Length > 0 and then New_Type'Length > 0 and then Old_Type /= New_Type then
            Put_Message ("Refused :rewire %" & Trimmed_Nat (Old_ID) & " -> %" & Trimmed_Nat (New_ID) &
                         ": type mismatch (" & Old_Type & " vs " & New_Type & ")", Message, Message_Len);
            return;
         end if;
         Batch := Item.Next_Delete_Batch;
         Item.Next_Delete_Batch := (if Item.Next_Delete_Batch = Positive'Last then 1 else Item.Next_Delete_Batch + 1);

         for I in 1 .. Item.Count loop
            declare
               S : constant History_Index := Slot (Item.Oldest, I - 1);
               E : Submission renames Item.Entries (S);
            begin
               if not E.Deleted and then E.Cell_ID /= No_Cell
                 and then E.Cell_ID /= Old_ID and then E.Cell_ID /= New_ID
                 and then Has_Dependency (E, Old_ID)
               then
                  declare
                     Rewritten : String (1 .. CCL.Language.DEFAULT_SOURCE_ROOM);
                     RW_Len    : Natural;
                     Changed   : Boolean;
                  begin
                     Rewrite_Reference
                       (E.Source (1 .. E.Source_Length), Old_ID, Old_Alias, New_ID,
                        Rewritten, RW_Len, Changed);
                     if Changed and then RW_Len > 0 then
                        declare
                           Rec : Undo_Record :=
                             (Kind => Undo_Edit, Batch_ID => Batch, Cell_ID => E.Cell_ID,
                              Edit_Index => I, others => <>);
                           Deps : Cell_Dep_Array;
                           Dep_Count : Cell_Dep_Count;
                           Eff : Boolean;
                           W : Watch_Kind;
                           WT : String (1 .. Maximum_Watch_Target);
                           WL : Natural;
                        begin
                           Rec.Old_Length := Natural'Min (E.Source_Length, 512);
                           Rec.Old_Source (1 .. Rec.Old_Length) := E.Source (1 .. Rec.Old_Length);
                           Push_Undo (Item, Rec);
                           E.Source := [others => ' '];
                           E.Source (1 .. RW_Len) := Rewritten (1 .. RW_Len);
                           E.Source_Length := RW_Len;
                           E.Source_Truncated := False;
                           Analyze_Source
                             (Item, Rewritten (1 .. RW_Len), Deps, Dep_Count, Eff, W, WT, WL,
                              Exclude_ID => E.Cell_ID);
                           E.Deps := Deps;
                           E.Dep_Count := Dep_Count;
                           E.Effectful := Eff;
                           E.Watch := W;
                           E.Watch_Target := WT;
                           E.Watch_Length := WL;
                           Rewired_Count := Rewired_Count + 1;
                        end;
                     end if;
                  end;
               end if;
            end;
         end loop;
         if Rewired_Count = 0 then
            Put_Message ("No live cells depend on %" & Trimmed_Nat (Old_ID), Message, Message_Len);
            return;
         end if;
         OK := True;
         Put_Message ("Rewired" & Natural'Image (Rewired_Count) & " cell(s) from %" &
                      Trimmed_Nat (Old_ID) & " -> %" & Trimmed_Nat (New_ID) & " (:undo to revert)",
                      Message, Message_Len);
      end;
   end Rewire_Cell;

   procedure Substitute_Cell_Refs
     (Source   : String;
      Mappings : Ref_Map_Array;
      Result   : out String;
      Length   : out Natural;
      Changed  : out Boolean)
   is
      I : Natural := Source'First;
      In_String : Boolean := False;
      procedure Put (S : String) is
      begin
         if Length + S'Length <= Result'Length then
            Result (Result'First + Length .. Result'First + Length + S'Length - 1) := S;
            Length := Length + S'Length;
         end if;
      end Put;
   begin
      Result := [others => ' '];
      Length := 0;
      Changed := False;
      if Mappings'Length = 0 then
         Put (Source);
         return;
      end if;
      while I <= Source'Last loop
         if In_String then
            if Source (I) = '\' and then I < Source'Last then
               Put (Source (I .. I + 1));
               I := I + 2;
            else
               Put ([1 => Source (I)]);
               if Source (I) = '"' then In_String := False; end if;
               I := I + 1;
            end if;
         elsif Source (I) = '"' then
            In_String := True;
            Put ("""");
            I := I + 1;
         elsif Source (I) = '#' then
            while I <= Source'Last and then Source (I) /= ASCII.LF loop
               Put ([1 => Source (I)]);
               I := I + 1;
            end loop;
         elsif Is_Name_Char (Source (I)) then
            declare
               Start_I : constant Natural := I;
               Matched : Boolean := False;
            begin
               while I <= Source'Last and then Is_Name_Char (Source (I)) loop
                  I := I + 1;
               end loop;
               declare
                  Tok : constant String := Source (Start_I .. I - 1);
                  Parsed_ID : Cell_Number;
                  Is_Ref    : Boolean;
               begin
                  Parse_Cell_Ref (Tok, Parsed_ID, Is_Ref);
                  for M of Mappings loop
                     if (Is_Ref and then Parsed_ID = M.Old_ID)
                       or else (M.Alias_Len > 0 and then Tok = M.Old_Alias (1 .. M.Alias_Len))
                     then
                        Put ("%" & Trimmed_Nat (M.New_ID));
                        if not (Is_Ref and then Parsed_ID = M.New_ID) then
                           Changed := True;
                        end if;
                        Matched := True;
                        exit;
                     end if;
                  end loop;
                  if not Matched then
                     Put (Tok);
                  end if;
               end;
            end;
         else
            Put ([1 => Source (I)]);
            I := I + 1;
         end if;
      end loop;
   end Substitute_Cell_Refs;

   function Mentions_Name (Text, Name : String) return Boolean is
      I : Natural := Text'First;
      In_String : Boolean := False;
   begin
      if Name'Length = 0 or else Text'Length < Name'Length then
         return False;
      end if;
      while I <= Text'Last loop
         if In_String then
            if Text (I) = '\' and then I < Text'Last then
               I := I + 2;
            else
               if Text (I) = '"' then In_String := False; end if;
               I := I + 1;
            end if;
         elsif Text (I) = '"' then
            In_String := True;
            I := I + 1;
         elsif Text (I) = '#' then
            while I <= Text'Last and then Text (I) /= ASCII.LF loop
               I := I + 1;
            end loop;
         elsif Is_Name_Char (Text (I)) then
            declare
               Start_I : constant Natural := I;
            begin
               while I <= Text'Last and then Is_Name_Char (Text (I)) loop
                  I := I + 1;
               end loop;
               if Text (Start_I .. I - 1) = Name then
                  return True;
               end if;
            end;
         else
            I := I + 1;
         end if;
      end loop;
      return False;
   end Mentions_Name;

   function Same_Outcome_Value
     (Left, Right : CCL.Language.Interpretation_Result) return Boolean is
   begin
      if Left.Status /= Right.Status or else Left.Has_Value /= Right.Has_Value then
         return False;
      end if;
      if Left.Status /= CCL.Language.Succeeded then
         return True;
      end if;
      return Result_Type_Image (Left) = Result_Type_Image (Right)
        and then Result_Value_Image (Left) = Result_Value_Image (Right);
   end Same_Outcome_Value;

   function Sheet_Source (Item : Session) return String is
      Out_Text : CCL.Held_Texts.Text := CCL.Held_Texts.To_Text ("(Sheet");
      procedure Append (S : String) is
      begin
         Out_Text := CCL.Held_Texts.To_Text (CCL.Held_Texts.Image (Out_Text) & S);
      end Append;
      procedure Append_Escaped (S : String) is
      begin
         Append ("""");
         for C of S loop
            case C is
               when '"' => Append ("\""");
               when '\' => Append ("\\");
               when ASCII.LF => Append ("\n");
               when ASCII.CR => Append ("\r");
               when ASCII.HT => Append ("\t");
               when others => Append ([1 => C]);
            end case;
         end loop;
         Append ("""");
      end Append_Escaped;
   begin
      for I in 1 .. Item.Count loop
         declare
            E : Submission renames Item.Entries (Slot (Item.Oldest, I - 1));
         begin
            if E.Cell_ID /= No_Cell and then not E.Deleted then
               Append (ASCII.LF & "  (Cell id => " & Trimmed_Nat (E.Cell_ID));
               if E.Alias_Length > 0 then
                  Append (" alias => ");
                  Append_Escaped (E.Alias (1 .. E.Alias_Length));
               end if;
               if E.Dep_Count > 0 then
                  Append (" deps => [");
                  for D in 1 .. E.Dep_Count loop
                     if D > 1 then Append (" "); end if;
                     Append (Trimmed_Nat (E.Deps (D)));
                  end loop;
                  Append ("]");
               end if;
               if E.Effectful then
                  Append (" effectful => true");
               end if;
               Append (" source => ");
               Append_Escaped (E.Source (1 .. E.Source_Length));
               Append (")");
            end if;
         end;
      end loop;
      Append (")");
      return CCL.Held_Texts.Image (Out_Text);
   end Sheet_Source;

   --  The next top-level form of Lisp source Text at or after Cursor: a
   --  bracketed form (strings and comments respected), a string, or an atom.
   procedure Next_Form
     (Text : String; Cursor : in out Positive; First, Last : out Natural; Found : out Boolean)
   is
      Depth : Natural := 0;
      In_String : Boolean := False;
   begin
      First := 0; Last := 0; Found := False;
      loop
         while Cursor <= Text'Last and then Is_Blank (Text (Cursor)) loop
            Cursor := Cursor + 1;
         end loop;
         exit when Cursor > Text'Last or else Text (Cursor) /= '#';
         while Cursor <= Text'Last and then Text (Cursor) /= ASCII.LF loop
            Cursor := Cursor + 1;
         end loop;
      end loop;
      if Cursor > Text'Last then return; end if;
      Found := True;
      First := Cursor;
      if Text (Cursor) in '(' | '[' | '"' then
         In_String := Text (Cursor) = '"';
         if not In_String then Depth := 1; end if;
         Cursor := Cursor + 1;
         while Cursor <= Text'Last loop
            if In_String then
               if Text (Cursor) = '\' then
                  Cursor := Cursor + 1;
               elsif Text (Cursor) = '"' then
                  In_String := False;
                  exit when Depth = 0;
               end if;
            elsif Text (Cursor) = '"' then
               In_String := True;
            elsif Text (Cursor) = '#' then
               while Cursor <= Text'Last and then Text (Cursor) /= ASCII.LF loop
                  Cursor := Cursor + 1;
               end loop;
            elsif Text (Cursor) in '(' | '[' then
               Depth := Depth + 1;
            elsif Text (Cursor) in ')' | ']' then
               exit when Depth <= 1;
               Depth := Depth - 1;
            end if;
            exit when Cursor = Text'Last;
            Cursor := Cursor + 1;
         end loop;
         Last := Natural'Min (Cursor, Text'Last);
         Cursor := Last + 1;
      else
         while Cursor <= Text'Last and then Is_Name_Char (Text (Cursor)) loop
            Cursor := Cursor + 1;
         end loop;
         Last := Cursor - 1;
      end if;
   end Next_Form;

   type Form_Kind is (Definition_Form, Value_Form, Body_Form);
   Placeholder_Body : constant String := "0";
   type Form is record
      Kind : Form_Kind := Body_Form;
      First, Last : Natural := 0;
      --  Definitions and values: the name. Values: the expression.
      Name_First, Name_Last : Natural := 0;
      Expression_First, Expression_Last : Natural := 0;
   end record;

   --  (define (f ...) ...) and (type T ...) define; (define x expr) keeps a value.
   function Classify (Text : String; First, Last : Natural) return Form is
      Result : Form := (First => First, Last => Last, others => <>);
      function Starts_With (Prefix : String) return Boolean is
        (Last - First + 1 > Prefix'Length and then
         Text (First .. First + Prefix'Length - 1) = Prefix and then
         Is_Blank (Text (First + Prefix'Length)));
      P : Natural;
   begin
      if Starts_With ("(define") or else Starts_With ("(type") or else Starts_With ("(alias") then
         P := First + (if Starts_With ("(define") then 7
                       elsif Starts_With ("(alias") then 6
                       else 5);
         while P <= Last and then Is_Blank (Text (P)) loop P := P + 1; end loop;
         if P > Last then return Result; end if;
         if Text (P) = '(' then
            if Starts_With ("(type") or else Starts_With ("(alias") then return Result; end if;
            Result.Kind := Definition_Form;
            P := P + 1;
         elsif Starts_With ("(type") or else Starts_With ("(alias") then
            Result.Kind := Definition_Form;
         else
            Result.Kind := Value_Form;
         end if;
         Result.Name_First := P;
         while P <= Last and then Is_Name_Char (Text (P)) loop P := P + 1; end loop;
         Result.Name_Last := P - 1;
         if Result.Name_Last < Result.Name_First then
            Result.Kind := Body_Form; return Result;
         end if;
         if Result.Kind = Value_Form then
            Result.Expression_First := P;
            Result.Expression_Last := Last - 1;
            --  A kept value's name is read here, not by the language: it must
            --  be an identifier (a letter, then letters, digits, - _ ?), or
            --  the form is left to the language, which reports it.
            if Text (Last) /= ')' or else Result.Expression_Last < Result.Expression_First or else
              Text (Result.Name_First) not in 'a' .. 'z' | 'A' .. 'Z' or else
              (for some C of Text (Result.Name_First .. Result.Name_Last) =>
                 C not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '?') or else
              Text (Result.Name_First .. Result.Name_Last) in "true" | "false"
            then
               Result.Kind := Body_Form;
            end if;
         end if;
      end if;
      return Result;
   end Classify;

   --  A literal the language reads back as the same value, if there is one.
   procedure Literal_Of
     (Outcome : CCL.Language.Interpretation_Result; Literal : out String;
      Length : out Natural; Kept : out Boolean)
   is
      procedure Add (Text : String) is
      begin
         if Kept and then Text'Length <= Literal'Length - Length then
            Literal (Literal'First + Length .. Literal'First + Length + Text'Length - 1) := Text;
            Length := Length + Text'Length;
         else
            Kept := False;
         end if;
      end Add;
      procedure Add_Quoted (Text : String) is
      begin
         Add ("""");
         for C of Text loop
            case C is
               when '"' => Add ("\""");
               when '\' => Add ("\\");
               when ASCII.LF => Add ("\n");
               when ASCII.CR => Add ("\r");
               when ASCII.HT => Add ("\t");
               when ' ' .. '!' | '#' .. '[' | ']' .. '~' => Add ([1 => C]);
               when others => Kept := False;
            end case;
         end loop;
         Add ("""");
      end Add_Quoted;
      function Trimmed (Image : String) return String is
        (if Image'Length > 0 and then Image (Image'First) = ' '
         then Image (Image'First + 1 .. Image'Last) else Image);
      use type CCL.Language.Static_Type;
      Text_First : Positive := 1;
   begin
      Literal := [others => ' ']; Length := 0; Kept := True;
      if Outcome.Status /= CCL.Language.Succeeded or else not Outcome.Has_Value then
         Kept := False;
      elsif Outcome.Has_List then
         --  A complete list whose literal the reader accepts (at most 16).
         if Outcome.List_Total /= CCL.VM.Count_Of (Outcome.List_Length) or else Outcome.List_Length > 16 or else
           Outcome.List_Length = 0 or else
           Outcome.List_Element_Type not in CCL.Language.Integer_Type | CCL.Language.Boolean_Type |
             CCL.Language.String_Type
         then
            Kept := False;
         else
            Add ("[");
            for I in 1 .. Outcome.List_Length loop
               if I > 1 then Add (" "); end if;
               if Outcome.List_Element_Type = CCL.Language.String_Type then
                  Add_Quoted (Outcome.List_Text.Data (Text_First .. Natural (Outcome.List_Text_Ends (I))));
                  Text_First := Natural (Outcome.List_Text_Ends (I)) + 1;
               elsif Outcome.List_Element_Type = CCL.Language.Boolean_Type then
                  Add ((if Outcome.List_Values (I).Boolean then "true" else "false"));
               else
                  Add (Trimmed (Interfaces.Integer_64'Image (Outcome.List_Values (I).Integer)));
               end if;
            end loop;
            Add ("]");
         end if;
      elsif Outcome.Has_Stream then
         --  The session's own name for the stream; it grants nothing.
         Add ((if Outcome.Is_Task then "(task " else "(stream ") &
              Outcome.Stream_Element.Data (1 .. Outcome.Stream_Element.Length) &
              CCL.Streams.Handle'Image (Outcome.Stream) & ")");
      elsif Outcome.Has_Literal then
         --  Already the canonical literal the reader accepts.
         Add (CCL.Held_Texts.Image (Outcome.Literal));
      elsif Outcome.Has_Text then
         Add_Quoted (Outcome.Result_Text.Data (1 .. Outcome.Result_Text.Length));
      elsif Outcome.Has_Function or else Outcome.Has_Character then
         Kept := False;
      else
         case Result_Type (Outcome) is
            when CCL.Language.Integer_Type =>
               Add (Trimmed (Interfaces.Integer_64'Image (Outcome.Result_Value.Integer)));
            when CCL.Language.Boolean_Type =>
               Add ((if Outcome.Result_Value.Boolean then "true" else "false"));
            when CCL.Types.Declared_Type =>
               --  Enumeration members only (no payload): Type.Member.
               if Outcome.Variant_Payload_Type = CCL.Language.Unit_Type then
                  Add (CCL.Types.Image (Outcome.Variant_Type_Name) & "." &
                       CCL.Types.Image (Outcome.Variant_Member_Name));
               else
                  Kept := False;
               end if;
            when others => Kept := False;
         end case;
      end if;
   end Literal_Of;

   procedure Cell_Literal_Of
     (Outcome : CCL.Language.Interpretation_Result;
      Literal : out CCL.Held_Texts.Text;
      Kept    : out Boolean)
   is
      Buf : String (1 .. Maximum_Literal_Length);
      Len : Natural := 0;
   begin
      Literal := CCL.Held_Texts.Empty;
      Kept := False;
      if Outcome.Status /= CCL.Language.Succeeded or else not Outcome.Has_Value then
         return;
      end if;
      if Outcome.Has_Literal then
         Literal := Outcome.Literal;
         Kept := CCL.Held_Texts.Length (Literal) > 0;
      else
         Literal_Of (Outcome, Buf, Len, Kept);
         if Kept and then Len > 0 then
            Literal := CCL.Held_Texts.To_Text (Buf (1 .. Len));
         else
            Kept := False;
         end if;
      end if;
   end Cell_Literal_Of;

   procedure Store_Cell_Value
     (Item    : in out Session;
      Target  : History_Index;
      Outcome : CCL.Language.Interpretation_Result)
   is
      Lit  : CCL.Held_Texts.Text;
      Kept : Boolean;
   begin
      if Outcome.Status /= CCL.Language.Succeeded or else not Outcome.Has_Value then
         return;
      end if;
      if Item.Entries (Target).Cell_ID = No_Cell then
         return;
      end if;
      Cell_Literal_Of (Outcome, Lit, Kept);
      Item.Cell_Values (Target).ID := Item.Entries (Target).Cell_ID;
      Item.Cell_Values (Target).Has_Literal := Kept;
      if Kept then
         Item.Cell_Values (Target).Literal := Lit;
      else
         Item.Cell_Values (Target).Literal := CCL.Held_Texts.Empty;
      end if;
      Item.Cell_Values (Target).Stream :=
        (if Outcome.Has_Stream then Outcome.Stream else CCL.Streams.No_Handle);
      Item.Last_Good_Cell := Item.Entries (Target).Cell_ID;
      --  Keep any matching (define alias ...) kept value in lockstep on re-evaluation.
      if Item.Entries (Target).Alias_Length > 0 and then Kept then
         declare
            A : constant String :=
              Item.Entries (Target).Alias (1 .. Item.Entries (Target).Alias_Length);
            Lit_Str : constant String := CCL.Held_Texts.Image (Lit);
         begin
            for V in 1 .. Item.Value_Count loop
               if Item.Values (V).Name_Length = A'Length
                 and then Item.Values (V).Name (1 .. Item.Values (V).Name_Length) = A
               then
                  if Lit_Str'Length <= Maximum_Literal_Length then
                     Item.Values (V).Literal := [others => ' '];
                     Item.Values (V).Literal (1 .. Lit_Str'Length) := Lit_Str;
                     Item.Values (V).Literal_Length := Lit_Str'Length;
                  end if;
                  Item.Values (V).Stream := Item.Cell_Values (Target).Stream;
               end if;
            end loop;
         end;
      end if;
   end Store_Cell_Value;

   --  What one entry will change, and the program that checks and runs it.
   type Plan is record
      Program : CCL.Held_Texts.Text := CCL.Held_Texts.Empty;
      Definitions : String (1 .. Maximum_Definitions_Length) := [others => ' '];
      Definitions_Length : Natural range 0 .. Maximum_Definitions_Length := 0;
      Definition_Count : Natural := 0;
      Binding : Kept_Value;
      Fits : Boolean := True;
      --  The entry itself defines (a define or type form), new or again.
      Defines : Boolean := False;
      --  Where the entry's own text starts in Program: diagnostics are
      --  reported relative to what was typed.
      Entry_Offset : Natural := 0;
      Deps : Cell_Dep_Array := [others => 1];
      Dep_Count : Cell_Dep_Count := 0;
      Effectful : Boolean := False;
      Watch : Watch_Kind := No_Watch;
      Watch_Target : String (1 .. Maximum_Watch_Target) := [others => ' '];
      Watch_Length : Natural range 0 .. Maximum_Watch_Target := 0;
   end record;

   procedure Assemble
     (Item       : Session;
      Entry_Text : String;
      Drop_Body  : Boolean;
      Result     : out Plan;
      Exclude_ID : Cell_Number := No_Cell)
   is
      Maximum_Forms : constant := CCL.Language.MAX_FUNCTIONS + 2;
      type Form_Array is array (1 .. Maximum_Forms) of Form;
      Forms : Form_Array := [others => <>];
      Form_Count : Natural := 0;
      Used : array (1 .. Maximum_Forms) of Boolean := [others => False];
      Body_First : Natural := 0;
      Cursor : Positive := Entry_Text'First;
      First, Last : Natural;
      Found : Boolean;
      Names : String (1 .. 200) := [others => ' '];
      Names_Length : Natural := 0;
      Let_Depth : Natural := 0;

      procedure Add_Program (Text : String) is
      begin
         if not Result.Fits or else Text'Length = 0 then
            return;
         end if;
         if CCL.Held_Texts.Length (Result.Program) + Text'Length <= CCL.Language.SOURCE_CEILING then
            Result.Program := CCL.Held_Texts.To_Text (CCL.Held_Texts.Image (Result.Program) & Text);
         else
            Result.Fits := False;
         end if;
      end Add_Program;
      procedure Keep_Definition (Text : String) is
      begin
         if Result.Fits and then Text'Length + 1 <= Maximum_Definitions_Length - Result.Definitions_Length then
            Result.Definitions (Result.Definitions_Length + 1 .. Result.Definitions_Length + Text'Length) := Text;
            Result.Definitions_Length := Result.Definitions_Length + Text'Length + 1;
            Result.Definition_Count := Result.Definition_Count + 1;
         else
            Result.Fits := False;
         end if;
      end Keep_Definition;
      function Entry_Name (F : Form) return String is (Entry_Text (F.Name_First .. F.Name_Last));
      function Has_Kept_Name (Name : String) return Boolean is
        (for some V in 1 .. Item.Value_Count =>
           Item.Values (V).Name_Length = Name'Length and then
           Item.Values (V).Name (1 .. Item.Values (V).Name_Length) = Name);
   begin
      Result := (others => <>);
      Analyze_Source
        (Item, Entry_Text, Result.Deps, Result.Dep_Count, Result.Effectful,
         Result.Watch, Result.Watch_Target, Result.Watch_Length, Exclude_ID => Exclude_ID);
      --  The entry's forms: definitions, then at most one value or a body.
      loop
         exit when Cursor > Entry_Text'Last;
         Next_Form (Entry_Text, Cursor, First, Last, Found);
         exit when not Found;
         if Form_Count = Maximum_Forms then Result.Fits := False; return; end if;
         Form_Count := Form_Count + 1;
         Forms (Form_Count) := Classify (Entry_Text, First, Last);
         if Drop_Body and then Forms (Form_Count).Kind = Body_Form and then
           Entry_Text (First .. Last) = Placeholder_Body
         then
            Form_Count := Form_Count - 1;
            exit;
         elsif Forms (Form_Count).Kind = Body_Form or else
           (Forms (Form_Count).Kind = Value_Form and then Cursor <= Entry_Text'Last)
         then
            --  A body runs to the end of the entry; a value binding must be
            --  last, or it is ordinary (erroneous) source for the language.
            Forms (Form_Count).Kind := Body_Form;
            Body_First := First;
            exit;
         end if;
      end loop;

      --  Kept definitions in order, each replaced by the entry's definition
      --  of the same name; then the entry's new definitions.
      declare
         Kept_Cursor : Positive := 1;
         Kept : Form;
      begin
         while Item.Definitions_Length > 0 and then Kept_Cursor <= Item.Definitions_Length loop
            Next_Form (Item.Definitions (1 .. Item.Definitions_Length), Kept_Cursor, First, Last, Found);
            exit when not Found;
            Kept := Classify (Item.Definitions (1 .. Item.Definitions_Length), First, Last);
            Found := False;
            for F in 1 .. Form_Count loop
               if Forms (F).Kind = Definition_Form and then not Used (F) and then
                 Entry_Name (Forms (F)) = Item.Definitions (Kept.Name_First .. Kept.Name_Last)
               then
                  Keep_Definition (Entry_Text (Forms (F).First .. Forms (F).Last));
                  Used (F) := True;
                  Found := True;
                  exit;
               end if;
            end loop;
            if not Found then
               Keep_Definition (Item.Definitions (First .. Last));
            end if;
         end loop;
      end;
      for F in 1 .. Form_Count loop
         if Forms (F).Kind = Definition_Form then
            Result.Defines := True;
            if not Used (F) then
               Keep_Definition (Entry_Text (Forms (F).First .. Forms (F).Last));
            end if;
            if Names_Length + Entry_Name (Forms (F))'Length + 2 <= Names'Length then
               if Names_Length > 0 then
                  Names (Names_Length + 1 .. Names_Length + 2) := ", ";
                  Names_Length := Names_Length + 2;
               end if;
               Names (Names_Length + 1 .. Names_Length + Entry_Name (Forms (F))'Length) := Entry_Name (Forms (F));
               Names_Length := Names_Length + Entry_Name (Forms (F))'Length;
            end if;
         end if;
      end loop;
      Add_Program (Result.Definitions (1 .. Result.Definitions_Length));

      --  Selective kept-value bindings: emit ONLY named values actually
      --  referenced by this entry (or its kept function definitions), keeping
      --  program assembly O(in-degree) instead of O(N * total_literal_bytes).
      for V in 1 .. Item.Value_Count loop
         declare
            Alias_Name : constant String := Item.Values (V).Name (1 .. Item.Values (V).Name_Length);
            Referenced : constant Boolean :=
              Mentions_Name (Entry_Text, Alias_Name)
              or else Mentions_Name (Result.Definitions (1 .. Result.Definitions_Length), Alias_Name);
            Owned_By_Deleted : Boolean := False;
         begin
            if Referenced then
               for CI in 1 .. Item.Count loop
                  declare
                     CE : Submission renames Item.Entries (Slot (Item.Oldest, CI - 1));
                  begin
                     if CE.Alias_Length = Alias_Name'Length
                       and then CE.Alias (1 .. CE.Alias_Length) = Alias_Name
                     then
                        Owned_By_Deleted := CE.Deleted;
                     end if;
                  end;
               end loop;
               if not Owned_By_Deleted then
                  Add_Program ("(let ((" & Alias_Name & " " &
                               Item.Values (V).Literal (1 .. Item.Values (V).Literal_Length) & ")) ");
                  Let_Depth := Let_Depth + 1;
               end if;
            end if;
         end;
      end loop;
      --  Selective cell bindings (%N and any cell alias) ONLY for referenced upstream cells.
      for D in 1 .. Result.Dep_Count loop
         declare
            Dep_ID  : constant Positive := Result.Deps (D);
            Dep_Idx : constant History_Count := Index_Of_Cell (Item, Dep_ID);
         begin
            if Dep_Idx > 0 then
               declare
                  Dep_Slot : constant History_Index := Slot (Item.Oldest, Dep_Idx - 1);
                  CV : Cell_Value renames Item.Cell_Values (Dep_Slot);
                  CE : Submission renames Item.Entries (Dep_Slot);
               begin
                  if CV.Has_Literal and then CCL.Held_Texts.Length (CV.Literal) > 0 then
                     declare
                        Lit : constant String := CCL.Held_Texts.Image (CV.Literal);
                     begin
                        Add_Program ("(let ((%" & Trimmed_Nat (Dep_ID) & " " & Lit & ")) ");
                        Let_Depth := Let_Depth + 1;
                        if CE.Alias_Length > 0
                          and then not Has_Kept_Name (CE.Alias (1 .. CE.Alias_Length))
                        then
                           Add_Program
                             ("(let ((" & CE.Alias (1 .. CE.Alias_Length) & " " & Lit & ")) ");
                           Let_Depth := Let_Depth + 1;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;
      Result.Entry_Offset := CCL.Held_Texts.Length (Result.Program);
      if Form_Count > 0 and then Forms (Form_Count).Kind = Value_Form then
         declare
            F : constant Form := Forms (Form_Count);
         begin
            if F.Name_Last - F.Name_First + 1 <= CCL.Language.MAX_NAME_LENGTH then
               Result.Binding.Name_Length := F.Name_Last - F.Name_First + 1;
               Result.Binding.Name (1 .. Result.Binding.Name_Length) := Entry_Text (F.Name_First .. F.Name_Last);
            end if;
            Add_Program (Entry_Text (F.Expression_First .. F.Expression_Last));
         end;
      elsif Body_First > 0 then
         Add_Program (Entry_Text (Body_First .. Entry_Text'Last));
      else
         --  Definitions only: the result names what was defined.
         Add_Program ("""defined " & Names (1 .. Names_Length) & """");
      end if;
      for V in 1 .. Let_Depth loop
         Add_Program (")");
      end loop;
   end Assemble;

   --  Keep what a successful entry defined or bound.
   procedure Commit
     (Item : in out Session; Planned : Plan; Outcome : in out CCL.Language.Interpretation_Result)
   is
      Value : Kept_Value := Planned.Binding;
      Kept : Boolean;
      Slot_Index : Natural := 0;
   begin
      if Outcome.Status /= CCL.Language.Succeeded then return; end if;
      if Value.Name_Length > 0 then
         Literal_Of (Outcome, Value.Literal, Value.Literal_Length, Kept);
         Value.Stream := (if Outcome.Has_Stream then Outcome.Stream else CCL.Streams.No_Handle);
         for V in 1 .. Item.Value_Count loop
            if Item.Values (V).Name (1 .. Item.Values (V).Name_Length) = Value.Name (1 .. Value.Name_Length) then
               Slot_Index := V;
            end if;
         end loop;
         if Slot_Index = 0 and then Item.Value_Count = Maximum_Kept_Values then
            Kept := False;
         end if;
         if not Kept then
            Outcome.Status := CCL.Language.Session_Value_Not_Kept;
            return;
         end if;
         if Slot_Index = 0 then
            Item.Value_Count := Item.Value_Count + 1;
            Slot_Index := Item.Value_Count;
         end if;
         Item.Values (Slot_Index) := Value;
      end if;
      Item.Definitions := Planned.Definitions;
      Item.Definitions_Length := Planned.Definitions_Length;
      Item.Definition_Count := Natural'Min (Planned.Definition_Count, CCL.Language.MAX_FUNCTIONS);
   end Commit;

   --  A text result for session commands.
   procedure Show (Message : String; Outcome : out CCL.Language.Interpretation_Result) is
      Length : constant Natural := Natural'Min (Message'Length, Outcome.Result_Text.Data'Length);
   begin
      Outcome := (others => <>);
      Outcome.Status := CCL.Language.Succeeded;
      Outcome.Has_Value := True;
      Outcome.Has_Text := True;
      Outcome.Result_Text.Data (1 .. Length) := Message (Message'First .. Message'First + Length - 1);
      Outcome.Result_Text.Length := Length;
   end Show;

   procedure Note
     (Item : in out Session; Source, Message : String;
      Outcome : out CCL.Language.Interpretation_Result) is
   begin
      Show (Message, Outcome);
      Record_Submission (Item, Source, 0, Outcome, Assign_Cell => False);
   end Note;

   --  :env and :reset. True when Source was one of them.
   procedure Run_Command
     (Item : in out Session; Source : String; Outcome : out CCL.Language.Interpretation_Result;
      Handled : out Boolean)
   is
      First : Natural := Source'First;
      Last : Natural := Source'Last;
      Report : String (1 .. CCL.Language.MAX_TEXT_BYTES) := [others => ' '];
      Report_Length : Natural := 0;
      procedure Add (Text : String) is
      begin
         if Text'Length <= Report'Length - Report_Length then
            Report (Report_Length + 1 .. Report_Length + Text'Length) := Text;
            Report_Length := Report_Length + Text'Length;
         end if;
      end Add;
   begin
      Outcome := (others => <>);
      Handled := False;
      while First <= Last and then Is_Blank (Source (First)) loop First := First + 1; end loop;
      while Last >= First and then Is_Blank (Source (Last)) loop Last := Last - 1; end loop;
      if Source (First .. Last) = ":help" then
         Add ("Lisp or BASIC: (+ 20 22) or 20 + 22. Keep: FUNCTION f(x AS Integer) AS Integer ... END, " &
              "(define (f (x Integer)) Integer ...), LET x = ..., (define x ...). " &
              "Pipelines: xs | where(FUNCTION(n) n > 2) | sum. Commands: :env :reset :help" &
              " (Workbench: :files :save NAME :load NAME). Builtins:");
         for Operation in CCL.Language.Builtin_Operation range
           CCL.Language.Each_Builtin .. CCL.Language.Builtin_Operation'Last
         loop
            Add (" " & CCL.Language.Builtin_Name (Operation));
         end loop;
         Add (" length at concat to-string");
         Show (Report (1 .. Report_Length), Outcome);
         Handled := True;
      elsif Source (First .. Last) = ":reset" then
         Reset_Environment (Item);
         Show ("session environment cleared", Outcome);
         Handled := True;
      elsif Source (First .. Last) = ":sheet" then
         Show (Sheet_Source (Item), Outcome);
         Handled := True;
      elsif (Last - First >= 6 and then Source (First .. First + 6) = ":freeze")
        or else (Last - First >= 6 and then Source (First .. First + 6) = ":result")
      then
         declare
            P : Natural := First + 7;
            Tok1_F, Tok1_L, Tok2_F, Tok2_L, Tok3_F, Tok3_L : Natural;
            ID : Cell_Number := Item.Last_Good_Cell;
            Ref_OK : Boolean := ID /= No_Cell;
            Created : Boolean := False;
            Alias_Str : String (1 .. CCL.Language.MAX_NAME_LENGTH) := [others => ' '];
            Alias_Len : Natural := 0;
            procedure Next_Tok (TF, TL : out Natural) is
            begin
               while P <= Last and then Is_Blank (Source (P)) loop P := P + 1; end loop;
               TF := P;
               while P <= Last and then not Is_Blank (Source (P)) loop P := P + 1; end loop;
               TL := P - 1;
            end Next_Tok;
         begin
            Next_Tok (Tok1_F, Tok1_L);
            if Tok1_L >= Tok1_F then
               Parse_Cell_Ref (Source (Tok1_F .. Tok1_L), ID, Ref_OK);
               Next_Tok (Tok2_F, Tok2_L);
               if Tok2_L >= Tok2_F then
                  if Source (Tok2_F .. Tok2_L) = "as" then
                     Next_Tok (Tok3_F, Tok3_L);
                     if Tok3_L >= Tok3_F and then Tok3_L - Tok3_F + 1 <= Alias_Str'Length then
                        Alias_Len := Tok3_L - Tok3_F + 1;
                        Alias_Str (1 .. Alias_Len) := Source (Tok3_F .. Tok3_L);
                     end if;
                  elsif Tok2_L - Tok2_F + 1 <= Alias_Str'Length then
                     Alias_Len := Tok2_L - Tok2_F + 1;
                     Alias_Str (1 .. Alias_Len) := Source (Tok2_F .. Tok2_L);
                  end if;
               end if;
            end if;
            if Ref_OK and then ID /= No_Cell then
               Freeze_Cell (Item, ID, Alias_Str (1 .. Alias_Len), Outcome, Created);
               if not Created then
                  Show ("could not freeze %" & Trimmed_Nat (ID) & " (no value)", Outcome);
                  Record_Submission (Item, Source, 0, Outcome, Assign_Cell => False);
               end if;
            else
               Show ("usage: :freeze [%N] [as alias]", Outcome);
               Record_Submission (Item, Source, 0, Outcome, Assign_Cell => False);
            end if;
            Handled := True;
         end;
      elsif Last - First >= 5 and then Source (First .. First + 5) = ":name " then
         declare
            P : Natural := First + 6;
            Tok1_F, Tok1_L, Tok2_F, Tok2_L : Natural;
            ID : Cell_Number;
            Ref_OK, Alias_OK : Boolean;
         begin
            while P <= Last and then Is_Blank (Source (P)) loop P := P + 1; end loop;
            Tok1_F := P;
            while P <= Last and then not Is_Blank (Source (P)) loop P := P + 1; end loop;
            Tok1_L := P - 1;
            while P <= Last and then Is_Blank (Source (P)) loop P := P + 1; end loop;
            Tok2_F := P;
            while P <= Last and then not Is_Blank (Source (P)) loop P := P + 1; end loop;
            Tok2_L := P - 1;
            if Tok1_L >= Tok1_F and then Tok2_L >= Tok2_F then
               Parse_Cell_Ref (Source (Tok1_F .. Tok1_L), ID, Ref_OK);
               if Ref_OK then
                  Alias_Cell (Item, ID, Source (Tok2_F .. Tok2_L), Alias_OK);
                  if Alias_OK then
                     Show ("aliased %" & Trimmed_Nat (ID) & " as " & Source (Tok2_F .. Tok2_L), Outcome);
                  else
                     Show ("could not alias %" & Trimmed_Nat (ID) & " (cell missing or invalid name)", Outcome);
                  end if;
               else
                  Show ("usage: :name %N alias", Outcome);
               end if;
            else
               Show ("usage: :name %N alias", Outcome);
            end if;
            Handled := True;
         end;
      elsif Source (First .. Last) = ":env" then
         declare
            Cursor : Positive := 1;
            F_First, F_Last : Natural;
            Found : Boolean;
            F : Form;
            Count : Natural := 0;
         begin
            Add ("definitions:");
            while Item.Definitions_Length > 0 and then Cursor <= Item.Definitions_Length loop
               Next_Form (Item.Definitions (1 .. Item.Definitions_Length), Cursor, F_First, F_Last, Found);
               exit when not Found;
               F := Classify (Item.Definitions (1 .. Item.Definitions_Length), F_First, F_Last);
               Add ((if Count = 0 then " " else ", ") & Item.Definitions (F.Name_First .. F.Name_Last));
               Count := Count + 1;
            end loop;
            if Count = 0 then Add (" none"); end if;
            Add ("; values:");
            for V in 1 .. Item.Value_Count loop
               Add ((if V = 1 then " " else ", ") & Item.Values (V).Name (1 .. Item.Values (V).Name_Length) &
                    " = " & Item.Values (V).Literal (1 .. Item.Values (V).Literal_Length));
            end loop;
            if Item.Value_Count = 0 then Add (" none"); end if;
         end;
         Show (Report (1 .. Report_Length), Outcome);
         Handled := True;
      end if;
   end Run_Command;

   type Reading is record
      Basic_Tried : Boolean := False;
      --  BASIC definitions typed without a trailing expression: a placeholder
      --  body was added to lower them and must be dropped.
      Drop_Body : Boolean := False;
      Diagnostic : CCL.Language.Diagnostic_Code := CCL.Language.No_Diagnostic;
      Position : Natural := 0;
   end record;

   procedure Prepare
     (Item : Session; Source : String; Program : out CCL.Language.Views.Text;
      Read : out Reading)
   is
      Converted : CCL.Language.Views.Conversion;
      First : Natural := Source'First;
   begin
      Program := (others => <>);
      Read := (others => <>);
      while First <= Source'Last and then Source (First) in ' ' | ASCII.HT | ASCII.LF | ASCII.CR loop
         First := First + 1;
      end loop;
      if First <= Source'Last and then Source (First) /= '(' and then
        Source'Length <= CCL.Language.Views.Maximum_View_Length
      then
         CCL.Language.Views.Convert
           (Source, CCL.Language.Views.Basic, CCL.Language.Views.Lisp, Item.Catalog, Converted,
            Check => False);
         if Converted.Status = CCL.Language.Views.Converted then
            Program := Converted.Canonical;
            return;
         end if;
         Read := (Basic_Tried => True, Diagnostic => Converted.Diagnostic,
                  Position => Converted.Position, Drop_Body => False);
         --  FUNCTION/TYPE definitions on their own: lower with a placeholder
         --  body, which Assemble drops.
         if (Source'Last - First >= 8 and then Source (First .. First + 8) = "FUNCTION ") or else
           (Source'Last - First >= 4 and then Source (First .. First + 4) = "TYPE ")
         then
            declare
               Value : CCL.Language.Views.Conversion;
            begin
               if Source'Length + 2 <= CCL.Language.Views.Maximum_View_Length then
                  CCL.Language.Views.Convert
                    (Source & ASCII.LF & Placeholder_Body, CCL.Language.Views.Basic,
                     CCL.Language.Views.Lisp, Item.Catalog, Value, Check => False);
                  if Value.Status = CCL.Language.Views.Converted then
                     Program := Value.Canonical;
                     Read := (Drop_Body => True, others => <>);
                     return;
                  end if;
               end if;
            end;
         end if;
         --  LET x = expr on its own (no IN) keeps a value: (define x expr).
         declare
            P : Natural := First + 4;
            Name_First, Name_Last : Natural;
            Value : CCL.Language.Views.Conversion;
         begin
            if Source'Last - First >= 4 and then Source (First .. First + 3) = "LET " then
               while P <= Source'Last and then Is_Blank (Source (P)) loop P := P + 1; end loop;
               Name_First := P;
               while P <= Source'Last and then Is_Name_Char (Source (P)) and then Source (P) /= '=' loop
                  P := P + 1;
               end loop;
               Name_Last := P - 1;
               while P <= Source'Last and then Is_Blank (Source (P)) loop P := P + 1; end loop;
               if Name_Last >= Name_First and then P < Source'Last and then Source (P) = '=' then
                  CCL.Language.Views.Convert
                    (Source (P + 1 .. Source'Last), CCL.Language.Views.Basic, CCL.Language.Views.Lisp,
                     Item.Catalog, Value, Check => False);
                  if Value.Status = CCL.Language.Views.Converted and then
                    Value.Canonical.Length + (Name_Last - Name_First + 1) + 10 <= Program.Data'Length
                  then
                     declare
                        Text : constant String := "(define " & Source (Name_First .. Name_Last) & " " &
                          Value.Canonical.Data (1 .. Value.Canonical.Length) & ")";
                     begin
                        Program.Data (1 .. Text'Length) := Text;
                        Program.Length := Text'Length;
                        Read := (others => <>);
                        return;
                     end;
                  end if;
               end if;
            end if;
         end;
      end if;
      if Source'Length <= CCL.Language.Views.Maximum_View_Length then
         Program.Length := Source'Length;
         Program.Data (1 .. Source'Length) := Source;
      end if;
   end Prepare;

   --  Input that read neither as BASIC nor as Lisp was most likely meant as
   --  BASIC (it did not start with '('): report where BASIC went wrong.
   procedure Explain (Read : Reading; Outcome : in out CCL.Language.Interpretation_Result) is
   begin
      if Read.Basic_Tried and then Read.Diagnostic /= CCL.Language.No_Diagnostic and then
        Outcome.Status in CCL.Language.Parse_Failed | CCL.Language.Type_Check_Failed
      then
         Outcome.Diagnostic := Read.Diagnostic;
         Outcome.Diagnostic_Position := Read.Position;
      end if;
   end Explain;

   --  After evaluation: diagnostics relative to the typed entry, then keep
   --  what a successful entry defined or bound.
   --  Diagnostics relative to what was typed, and explained.
   procedure Report
     (Planned : Plan; Read : Reading; Outcome : in out CCL.Language.Interpretation_Result) is
   begin
      if Outcome.Diagnostic_Position > Planned.Entry_Offset then
         Outcome.Diagnostic_Position := Outcome.Diagnostic_Position - Planned.Entry_Offset;
      elsif Outcome.Diagnostic_Position > 0 and then Planned.Entry_Offset > 0 then
         --  Inside a kept definition (a redefinition broke a dependent).
         Outcome.Diagnostic_Position := 0;
      end if;
      Explain (Read, Outcome);
   end Report;

   procedure Finish
     (Item : in out Session; Planned : Plan; Read : Reading;
      Outcome : in out CCL.Language.Interpretation_Result) is
   begin
      Report (Planned, Read, Outcome);
      Commit (Item, Planned, Outcome);
   end Finish;

   procedure Too_Large (Outcome : out CCL.Language.Interpretation_Result) is
   begin
      Outcome := (others => <>);
      Outcome.Status := CCL.Language.Parse_Failed;
      Outcome.Diagnostic := CCL.Language.Source_Too_Long;
   end Too_Large;

   procedure Submit
     (Item : in out Session; Source : String; Fuel : Fuel_Budget;
      Outcome : out CCL.Language.Interpretation_Result)
   is
      Resolved : constant String := Resolve_Latest_Ref (Item, Source);
      Program : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
      Handled : Boolean;
   begin
      Run_Command (Item, Resolved, Outcome, Handled);
      if not Handled then
         if Resolved'Length > CCL.Language.DEFAULT_SOURCE_ROOM then
            Too_Large (Outcome);
         else
            Prepare (Item, Resolved, Program, Read);
            Assemble (Item, Program.Data (1 .. Program.Length), Read.Drop_Body, Planned);
            if Planned.Fits then
               CCL.Evaluation.Evaluate
                 (CCL.Held_Texts.Image (Planned.Program), Fuel, Item.Catalog, Outcome);
               Finish (Item, Planned, Read, Outcome);
            else
               Too_Large (Outcome);
            end if;
         end if;
      end if;
      if not (Handled and then Resolved'Length >= 7
              and then (Resolved (Resolved'First .. Resolved'First + 6) = ":freeze"
                        or else Resolved (Resolved'First .. Resolved'First + 6) = ":result"))
      then
         Record_Submission
           (Item, Resolved, Fuel, Outcome,
            Assign_Cell => not Handled,
            Alias_Name => Planned.Binding.Name (1 .. Planned.Binding.Name_Length),
            Deps => Planned.Deps,
            Dep_Count => Planned.Dep_Count,
            Effectful => Planned.Effectful,
            Watch => Planned.Watch,
            Watch_Target => Planned.Watch_Target (1 .. Planned.Watch_Length));
         if not Handled and then Item.Count > 0 then
            Store_Cell_Value (Item, Slot (Item.Oldest, Item.Count - 1), Outcome);
         end if;
      end if;
   end Submit;

   procedure Submit_With_Host
     (Item : in out Session; Source : String; Fuel : Fuel_Budget;
      Grants : CCL.Catalog.Granted_Bindings; Context : in out Host_Context;
      Outcome : out CCL.Language.Interpretation_Result)
   is
      procedure Evaluate is new CCL.Evaluation.Evaluate_With_Host (Host_Context, Invoke);
      Resolved : constant String := Resolve_Latest_Ref (Item, Source);
      Program : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
      Handled : Boolean;
   begin
      --  Evaluate the original source, never a truncated history copy.
      Run_Command (Item, Resolved, Outcome, Handled);
      if not Handled then
         if Resolved'Length > CCL.Language.DEFAULT_SOURCE_ROOM then
            Too_Large (Outcome);
         else
            Prepare (Item, Resolved, Program, Read);
            Assemble (Item, Program.Data (1 .. Program.Length), Read.Drop_Body, Planned);
            if Planned.Fits then
               Evaluate (CCL.Held_Texts.Image (Planned.Program), Fuel, Item.Catalog,
                         Grants, Context, Outcome);
               Finish (Item, Planned, Read, Outcome);
            else
               Too_Large (Outcome);
            end if;
         end if;
      end if;
      if not (Handled and then Resolved'Length >= 7
              and then (Resolved (Resolved'First .. Resolved'First + 6) = ":freeze"
                        or else Resolved (Resolved'First .. Resolved'First + 6) = ":result"))
      then
         Record_Submission
           (Item, Resolved, Fuel, Outcome,
            Assign_Cell => not Handled,
            Alias_Name => Planned.Binding.Name (1 .. Planned.Binding.Name_Length),
            Deps => Planned.Deps,
            Dep_Count => Planned.Dep_Count,
            Effectful => Planned.Effectful,
            Watch => Planned.Watch,
            Watch_Target => Planned.Watch_Target (1 .. Planned.Watch_Length));
         if not Handled and then Item.Count > 0 then
            Store_Cell_Value (Item, Slot (Item.Oldest, Item.Count - 1), Outcome);
         end if;
      end if;
   end Submit_With_Host;

   procedure Submit_With_Values
     (Item : in out Session; Source : String; Fuel : Fuel_Budget;
      Grants : CCL.Catalog.Granted_Bindings; Context : in out Host_Context;
      Outcome : out CCL.Language.Interpretation_Result;
      Shown : String := "")
   is
      procedure Evaluate is new CCL.Evaluation.Evaluate_With_Values
        (Host_Context, Invoke, Read_Stream => Read_Stream);
      Resolved : constant String := Resolve_Latest_Ref (Item, Source);
      Program : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
      Handled : Boolean;
   begin
      Run_Command (Item, Resolved, Outcome, Handled);
      if not Handled then
         if Resolved'Length > CCL.Language.DEFAULT_SOURCE_ROOM then
            Too_Large (Outcome);
         else
            Prepare (Item, Resolved, Program, Read);
            Assemble (Item, Program.Data (1 .. Program.Length), Read.Drop_Body, Planned);
            if Planned.Fits then
               Evaluate (CCL.Held_Texts.Image (Planned.Program), Fuel, Item.Catalog,
                         Grants, Context, Outcome);
               Finish (Item, Planned, Read, Outcome);
            else
               Too_Large (Outcome);
            end if;
         end if;
      end if;
      if not (Handled and then Resolved'Length >= 7
              and then (Resolved (Resolved'First .. Resolved'First + 6) = ":freeze"
                        or else Resolved (Resolved'First .. Resolved'First + 6) = ":result"))
      then
         Record_Submission
           (Item, (if Shown'Length > 0 then Shown else Resolved), Fuel, Outcome,
            Assign_Cell => not Handled and then Shown'Length = 0,
            Alias_Name => Planned.Binding.Name (1 .. Planned.Binding.Name_Length),
            Deps => Planned.Deps,
            Dep_Count => Planned.Dep_Count,
            Effectful => Planned.Effectful,
            Watch => Planned.Watch,
            Watch_Target => Planned.Watch_Target (1 .. Planned.Watch_Length));
         if not Handled and then Item.Count > 0 then
            Store_Cell_Value (Item, Slot (Item.Oldest, Item.Count - 1), Outcome);
         end if;
      end if;
   end Submit_With_Values;

   procedure Reevaluate_With_Values
     (Item : in out Session; Index : History_Index; Fuel : Fuel_Budget;
      Grants : CCL.Catalog.Granted_Bindings; Context : in out Host_Context;
      Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean)
   is
      procedure Evaluate is new CCL.Evaluation.Evaluate_With_Values
        (Host_Context, Invoke, Read_Stream => Read_Stream);
      Entry_Value : Submission;
      Found : Boolean;
      Program : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
      Target : History_Index;
   begin
      Outcome := (others => <>);
      Reevaluated := False;
      Recall (Item, Index, Entry_Value, Found);
      if not Found or else Entry_Value.Deleted or else Entry_Value.Source_Truncated
        or else Entry_Value.Source_Length = 0 or else Entry_Value.Source (1) = ':'
      then
         return;
      end if;
      --  Orphaned cell: upstream cell was deleted; show explicit, actionable status.
      declare
         Missing : constant Cell_Number := Deleted_Dependency (Item, Entry_Value);
      begin
         if Missing /= No_Cell then
            Target := Slot (Item.Oldest, Index - 1);
            Outcome := (others => <>);
            Outcome.Status := CCL.Language.Host_Call_Failed;
            Outcome.Failed_Operation := CCL.Types.Named ("%" & Trimmed_Nat (Missing));
            Outcome.Failure := CuBit.Failures.Failed
              (CuBit.Failures.Not_Found,
               "cell was deleted",
               "edit this cell to rewire, or :undo to restore %" & Trimmed_Nat (Missing));
            Item.Entries (Target).Outcome := Outcome;
            Item.Cell_Values (Target).Has_Literal := False;
            Reevaluated := True;
            return;
         end if;
      end;
      Prepare (Item, Entry_Value.Source (1 .. Entry_Value.Source_Length), Program, Read);
      Assemble (Item, Program.Data (1 .. Program.Length), Read.Drop_Body, Planned,
                Exclude_ID => Entry_Value.Cell_ID);
      --  Skip function/type definitions; allow plain expressions and named value cells.
      if not Planned.Fits or else Planned.Defines then
         return;
      end if;
      Evaluate (CCL.Held_Texts.Image (Planned.Program), Fuel, Item.Catalog,
                Grants, Context, Outcome);
      Report (Planned, Read, Outcome);
      Target := Slot (Item.Oldest, Index - 1);
      Item.Entries (Target).Outcome := Outcome;
      Store_Cell_Value (Item, Target, Outcome);
      Reevaluated := True;
   end Reevaluate_With_Values;

   procedure Resume_With_Values
     (Item : in out Session; Index : History_Index; Fuel : Fuel_Budget;
      Grants : CCL.Catalog.Granted_Bindings; Context : in out Host_Context;
      Outcome : out CCL.Language.Interpretation_Result; Resumed : out Boolean)
   is
      procedure Evaluate is new CCL.Evaluation.Evaluate_With_Values
        (Host_Context, Invoke, Read_Stream => Read_Stream);
      Entry_Value : Submission;
      Found : Boolean;
      Program : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
      Target : History_Index;
   begin
      Outcome := (others => <>);
      Resumed := False;
      Recall (Item, Index, Entry_Value, Found);
      if not Found or else Entry_Value.Outcome.Status /= CCL.Language.Waiting_On_Task or else
        Entry_Value.Source_Truncated or else Entry_Value.Source_Length = 0
      then
         return;
      end if;
      Prepare (Item, Entry_Value.Source (1 .. Entry_Value.Source_Length), Program, Read);
      Assemble (Item, Program.Data (1 .. Program.Length), Read.Drop_Body, Planned,
                Exclude_ID => Entry_Value.Cell_ID);
      if not Planned.Fits then
         return;
      end if;
      Evaluate (CCL.Held_Texts.Image (Planned.Program), Fuel, Item.Catalog,
                Grants, Context, Outcome);
      --  Still waiting (on a later task of the same entry): nothing to bind yet.
      if Outcome.Status = CCL.Language.Waiting_On_Task then
         Report (Planned, Read, Outcome);
      else
         Finish (Item, Planned, Read, Outcome);
      end if;
      Target := Slot (Item.Oldest, Index - 1);
      Item.Entries (Target).Outcome := Outcome;
      if Outcome.Status /= CCL.Language.Waiting_On_Task then
         Store_Cell_Value (Item, Target, Outcome);
      end if;
      Resumed := True;
   end Resume_With_Values;

   function Waiting_Entry (Item : Session; Waited_On : CCL.Streams.Handle) return History_Count is
      use type CCL.Streams.Handle;
      Entry_Value : Submission;
      Found : Boolean;
   begin
      for Index in 1 .. Length (Item) loop
         Recall (Item, Index, Entry_Value, Found);
         if Found and then Entry_Value.Outcome.Status = CCL.Language.Waiting_On_Task and then
           Entry_Value.Outcome.Waited_On = Waited_On
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Waiting_Entry;

   procedure Abandon_Wait
     (Item : in out Session; Index : History_Index; Why : CuBit.Failures.Failure) is
   begin
      if Index <= Length (Item) then
         declare
            Outcome : CCL.Language.Interpretation_Result renames
              Item.Entries (Slot (Item.Oldest, Index - 1)).Outcome;
         begin
            if Outcome.Status = CCL.Language.Waiting_On_Task then
               Outcome.Status := CCL.Language.Host_Call_Failed;
               Outcome.Failure := Why;
            end if;
         end;
      end if;
   end Abandon_Wait;

   procedure View_Source
     (Item : Session; Source : String; Into : CCL.Language.Views.Surface;
      Shown : out CCL.Language.Views.Text; Converted : out Boolean)
   is
      package V renames CCL.Language.Views;
      use type V.Surface;
      From : V.Surface;
      Alone : V.Conversion;
      procedure Keep (Text : String) is
      begin
         Shown.Length := Text'Length;
         Shown.Data (1 .. Text'Length) := Text;
         Converted := True;
      end Keep;
   begin
      Shown := (others => <>);
      Converted := False;
      if Source'Length = 0 or else Source'Length > CCL.Language.DEFAULT_SOURCE_ROOM then return; end if;
      --  Session commands read the same in both notations.
      if Source (Source'First) = ':' then Keep (Source); return; end if;
      From := V.Detect (Source);
      if From = Into then Keep (Source); return; end if;
      --  BASIC lowers to Lisp without its context; Lisp is checked first.
      V.Convert (Source, From, Into, Item.Catalog, Alone, Check => From = V.Lisp);
      if Alone.Status = V.Converted then
         --  Unchecked BASIC lowering fills only Canonical, the Lisp itself.
         Shown := (if From = V.Lisp then Alone.Rendered else Alone.Canonical);
         Converted := True;
         return;
      end if;
      if From /= V.Lisp then return; end if;
      --  In the session's context: the program it would run, converted
      --  whole, then the entry's own node cut out of the rendering.
      declare
         Prepared : V.Text;
         Read : Reading;
         Planned : Plan;
         Whole : V.Conversion;
         Best : CCL.Language.Node_Reference := CCL.Language.NO_NODE;
         Best_End : Natural := 0;
      begin
         Prepare (Item, Source, Prepared, Read);
         Assemble (Item, Prepared.Data (1 .. Prepared.Length), Read.Drop_Body, Planned);
         if not Planned.Fits or else Planned.Binding.Name_Length > 0 or else Planned.Defines
           or else CCL.Held_Texts.Length (Planned.Program) > CCL.Language.Views.Maximum_View_Length
         then
            return;
         end if;
         V.Convert (CCL.Held_Texts.Image (Planned.Program), V.Lisp, Into,
                    Item.Catalog, Whole);
         if Whole.Status /= V.Converted then return; end if;
         --  The outermost node that starts where the entry does.
         for N in Whole.Input_Nodes'Range loop
            if Whole.Input_Nodes (N).First = Planned.Entry_Offset + 1 and then
              Whole.Input_Nodes (N).After_Last > Best_End
            then
               Best := N; Best_End := Whole.Input_Nodes (N).After_Last;
            end if;
         end loop;
         if Best = CCL.Language.NO_NODE then return; end if;
         declare
            S : constant V.Span := Whole.Output_Nodes (Best);
         begin
            if S.First in 1 .. Whole.Rendered.Length and then S.After_Last in S.First + 1 .. Whole.Rendered.Length + 1 then
               Keep (Whole.Rendered.Data (S.First .. S.After_Last - 1));
            end if;
         end;
      end;
   end View_Source;

   procedure Expression_Program
     (Item : Session; Source : String; Program : out String; Length : out Natural;
      Plain : out Boolean)
   is
      Prepared : CCL.Language.Views.Text;
      Read : Reading;
      Planned : Plan;
   begin
      Program := [others => ' '];
      Length := 0;
      Plain := False;
      if Source'Length = 0 or else Source (Source'First) = ':' then return; end if;
      Prepare (Item, Source, Prepared, Read);
      Assemble (Item, Prepared.Data (1 .. Prepared.Length), Read.Drop_Body, Planned);
      if Planned.Fits and then Planned.Binding.Name_Length = 0 and then not Planned.Defines and then
        CCL.Held_Texts.Length (Planned.Program) <= Program'Length
      then
         Length := CCL.Held_Texts.Length (Planned.Program);
         Program (1 .. Length) := CCL.Held_Texts.Image (Planned.Program);
         Plain := True;
      end if;
   end Expression_Program;

   function Result_Type (Outcome : CCL.Language.Interpretation_Result)
     return CCL.Language.Static_Type is
   begin
      if Outcome.Status /= CCL.Language.Succeeded or else not Outcome.Has_Value then
         return CCL.Language.Invalid_Type;
      elsif Outcome.Has_List then return Outcome.List_Type;
      elsif Outcome.Has_Function then return CCL.Language.Invalid_Type;
      elsif Outcome.Has_Literal then return Outcome.Literal_Type;
      elsif Outcome.Has_Text then return CCL.Language.String_Type;
      elsif Outcome.Has_Character then return CCL.Language.Character_Type;
      elsif Outcome.Variant_Type in CCL.Types.Declared_Type then return Outcome.Variant_Type;
      elsif Outcome.Result_Value.Kind = CCL.VM.Integer_Value then return CCL.Language.Integer_Type;
      elsif Outcome.Result_Value.Kind = CCL.VM.Boolean_Value then return CCL.Language.Boolean_Type;
      else return CCL.Language.Invalid_Type;
      end if;
   end Result_Type;

   --  One line for a list result: List<Integer>: [10, 20, 30]. Strings are
   --  quoted; enumeration members show their position until results carry
   --  member names.
   function List_Image (Outcome : CCL.Language.Interpretation_Result) return String is
      use type CCL.Language.Static_Type;
      use type Interfaces.Integer_64;
      Maximum : constant := 2 * CCL.Language.MAX_TEXT_BYTES;
      Buffer : String (1 .. Maximum) := [others => ' '];
      Last : Natural range 0 .. Maximum := 0;
      Text_First : Positive := 1;
      Element_Type : constant CCL.Language.Static_Type := Outcome.List_Element_Type;
      procedure Add (Item : String) is
      begin
         if Item'Length <= Maximum - Last then
            Buffer (Last + 1 .. Last + Item'Length) := Item;
            Last := Last + Item'Length;
         end if;
      end Add;
      function Trimmed (Item : String) return String is
        (if Item'Length > 0 and then Item (Item'First) = ' '
         then Item (Item'First + 1 .. Item'Last) else Item);
   begin
      for I in 1 .. Outcome.List_Length loop
         if I > 1 then Add (", "); end if;
         if Element_Type = CCL.Language.String_Type then
            Add ('"' & Outcome.List_Text.Data
                   (Text_First .. Natural (Outcome.List_Text_Ends (I))) & '"');
            Text_First := Natural (Outcome.List_Text_Ends (I)) + 1;
         elsif Element_Type = CCL.Language.Boolean_Type then
            Add ((if Outcome.List_Values (I).Boolean then "true" else "false"));
         elsif Element_Type = CCL.Language.Character_Type then
            Add ("'" & Character'Val (Natural (Outcome.List_Values (I).Integer mod 256)) & "'");
         elsif Element_Type = CCL.Language.Integer_Type then
            Add (Trimmed (Interfaces.Integer_64'Image (Outcome.List_Values (I).Integer)));
         else
            Add ("#" & Trimmed (Interfaces.Integer_64'Image (Outcome.List_Values (I).Integer)));
         end if;
      end loop;
      if Outcome.List_Total > CCL.VM.Count_Of (Outcome.List_Length) then
         Add ((if Outcome.List_Length > 0 then ", " else "") & "... " &
              Trimmed (Natural'Image (Outcome.List_Total - CCL.VM.Count_Of (Outcome.List_Length))) & " more");
      end if;
      return "List<" &
        (if Element_Type = CCL.Language.String_Type then "String"
         elsif Element_Type = CCL.Language.Boolean_Type then "Boolean"
         elsif Element_Type = CCL.Language.Character_Type then "Character"
         elsif Element_Type = CCL.Language.Integer_Type then "Integer"
         else "enumeration") & ">: [" & Buffer (1 .. Last) & "]";
   end List_Image;

   function Trimmed_Image (Value : Interfaces.Integer_64) return String is
     (if Interfaces."<" (Value, 0) then Interfaces.Integer_64'Image (Value)
      else Interfaces.Integer_64'Image (Value)
             (2 .. Interfaces.Integer_64'Image (Value)'Last));

   function Result_Type_Image (Outcome : CCL.Language.Interpretation_Result) return String is
   begin
      if Outcome.Status /= CCL.Language.Succeeded then
         return "";
      elsif Outcome.Has_Stream then
         return (if Outcome.Is_Task then "Task<" else "Stream<") &
           Outcome.Stream_Element.Data (1 .. Outcome.Stream_Element.Length) & ">";
      elsif Outcome.Has_List then
         declare
            Image : constant String := List_Image (Outcome);
            Separator : Natural := Image'First;
         begin
            while Separator < Image'Last and then Image (Separator) /= ':' loop
               pragma Loop_Invariant (Separator in Image'Range);
               pragma Loop_Variant (Increases => Separator);
               Separator := Separator + 1;
            end loop;
            return Image (Image'First .. Separator - 1);
         end;
      elsif Outcome.Has_Function then
         return "Function";
      elsif Outcome.Has_Literal then
         declare
            Name : constant String := CCL.Types.Image (Outcome.Literal_Type_Name);
            List_Prefix : constant String := "List-";
         begin
            --  The registry names List<T> "List-T"; show it as written.
            return (if Name'Length > List_Prefix'Length and then
                      Name (Name'First .. Name'First + List_Prefix'Length - 1) = List_Prefix
                    then "List<" & Name (Name'First + List_Prefix'Length .. Name'Last) & ">"
                    else Name);
         end;
      end if;
      case Result_Type (Outcome) is
         when CCL.Language.Integer_Type => return "Integer";
         when CCL.Language.Boolean_Type => return "Boolean";
         when CCL.Language.String_Type => return "String";
         when CCL.Language.Character_Type => return "Character";
         when CCL.Language.Invalid_Type => return "";
         when CCL.Language.Handler_Type => return "Handler";
         when CCL.Language.Unit_Type => return "Unit";
         when CCL.Types.Declared_Type => return CCL.Types.Image (Outcome.Variant_Type_Name);
      end case;
   end Result_Type_Image;

   function Result_Value_Image (Outcome : CCL.Language.Interpretation_Result) return String is
   begin
      if Outcome.Status = CCL.Language.Host_Import_Required then
         return CCL.Diagnostics.Message (Outcome.Status);
      elsif Outcome.Status in CCL.Language.Host_Call_Failed | CCL.Language.Host_Authority_Denied |
                              CCL.Language.Host_Contract_Unsupported and then
        Outcome.Failed_Operation.Length > 0
      then
         --  Which operation, why, and how to allow it (docs/ccl-errors.md).
         return CuBit.Failures.Explain (CCL.Types.Image (Outcome.Failed_Operation), Outcome.Failure);
      elsif Outcome.Status = CCL.Language.Result_Too_Large then
         --  How large, and how to take it in parts (a list) or narrow it.
         return CCL.Diagnostics.Message (Outcome.Status) &
           (if Outcome.List_Total > 0
            then ":" & Natural'Image (Outcome.List_Total) & " elements; take it in parts, " &
                 "(first 10 x) or (last 10 x)"
            else "; take fewer fields or shorter texts");
      elsif Outcome.Status /= CCL.Language.Succeeded then
         return CCL.Diagnostics.Message (Outcome.Status) &
           (if Outcome.Diagnostic = CCL.Language.No_Diagnostic then ""
            --  A type mismatch names what wanted which type, and what it got.
            elsif Outcome.Diagnostic = CCL.Language.Field_Type_Mismatch
              and then Outcome.Diagnostic_Expected.Length > 0 and then Outcome.Diagnostic_Found.Length > 0
            then ": field " & CCL.Types.Image (Outcome.Diagnostic_Subject) & " takes " &
                 CCL.Types.Image (Outcome.Diagnostic_Expected) & ", not " &
                 CCL.Types.Image (Outcome.Diagnostic_Found)
            elsif Outcome.Diagnostic = CCL.Language.Argument_Type_Mismatch
              and then Outcome.Diagnostic_Expected.Length > 0 and then Outcome.Diagnostic_Found.Length > 0
            then ": " & CCL.Types.Image (Outcome.Diagnostic_Subject) & " takes " &
                 CCL.Types.Image (Outcome.Diagnostic_Expected) & ", not " &
                 CCL.Types.Image (Outcome.Diagnostic_Found)
            elsif Outcome.Diagnostic_Subject.Length > 0
            then ": field " & CCL.Types.Image (Outcome.Diagnostic_Subject) & ": " &
                 CCL.Diagnostics.Message (Outcome.Diagnostic)
            else ": " & CCL.Diagnostics.Message (Outcome.Diagnostic)) &
           (if Outcome.Diagnostic_Position = 0 then ""
            else " at character" & Natural'Image (Outcome.Diagnostic_Position));
      elsif Outcome.Has_Stream and then Outcome.Is_Task then
         --  Its state when the entry ran (or last re-ran, as a live card).
         return (if Outcome.Task_Done
                 then "Done " & CCL.Held_Texts.Image (Outcome.Task_Value)
                 else "Running");
      elsif Outcome.Has_Stream then
         --  A description, never a literal: # starts a comment, so it
         --  cannot be typed back in.
         return "#<stream" & CCL.Streams.Handle'Image (Outcome.Stream) & ">";
      elsif Outcome.Has_List then
         declare
            Image : constant String := List_Image (Outcome);
            Separator : Natural := Image'First;
         begin
            while Separator < Image'Last and then Image (Separator) /= ':' loop
               pragma Loop_Invariant (Separator in Image'Range);
               pragma Loop_Variant (Increases => Separator);
               Separator := Separator + 1;
            end loop;
            return Image (Natural'Min (Separator + 2, Image'Last + 1) .. Image'Last);
         end;
      elsif Outcome.Has_Function then
         return CCL.Types.Image (Outcome.Function_Name);
      elsif Outcome.Has_Literal then
         return CCL.Held_Texts.Image (Outcome.Literal);
      end if;
      case Result_Type (Outcome) is
         when CCL.Language.Integer_Type => return Trimmed_Image (Outcome.Result_Value.Integer);
         when CCL.Language.Boolean_Type =>
            return (if Outcome.Result_Value.Boolean then "true" else "false");
         when CCL.Language.String_Type =>
            return Outcome.Result_Text.Data (1 .. Outcome.Result_Text.Length);
         when CCL.Language.Character_Type => return [1 => Outcome.Result_Character];
         when CCL.Language.Invalid_Type => return "ok";
         when CCL.Language.Handler_Type | CCL.Language.Unit_Type => return "";
         when CCL.Types.Declared_Type =>
            return CCL.Types.Image (Outcome.Variant_Member_Name) &
              (case Outcome.Variant_Payload_Type is
                when CCL.Language.Integer_Type => "(" & Interfaces.Integer_64'Image (Outcome.Result_Value.Integer) & ")",
                when CCL.Language.Boolean_Type => (if Outcome.Result_Value.Boolean then "(true)" else "(false)"),
                when others => "");
      end case;
   end Result_Value_Image;

   function Result_Image (Outcome : CCL.Language.Interpretation_Result) return String is
      Type_Image : constant String := Result_Type_Image (Outcome);
      Value_Image : constant String := Result_Value_Image (Outcome);
   begin
      if Type_Image'Length = 0 then
         return Value_Image;
      elsif Value_Image'Length = 0 then
         return Type_Image;
      elsif Outcome.Status = CCL.Language.Succeeded and then not Outcome.Has_List and then
        not Outcome.Has_Function and then not Outcome.Has_Literal and then
        Result_Type (Outcome) in CCL.Types.Declared_Type
      then
         --  A variant reads as it is written: Type.Member(payload).
         return Type_Image & "." & Value_Image;
      else
         return Type_Image & ": " & Value_Image;
      end if;
   end Result_Image;
end CCL.Sessions;
