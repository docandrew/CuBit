------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Notes_CCL: CCL RPC operations and com.cubit-os.notes.todos
--  typed outlet codec for cross-app Calendar & Alerts sync.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Notes_CCL is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Same_CI (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower (A (A'First + I)) /= To_Lower (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Same_CI;

   function Trim (Text : String) return String is
      First : Natural := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then (Text (First) = ' ' or else Text (First) = ASCII.HT) loop
         First := First + 1;
      end loop;
      while Last >= First and then (Text (Last) = ' ' or else Text (Last) = ASCII.HT) loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return Text (First .. Last);
   end Trim;

   procedure Append (Buf : in out String; Len : in out Natural; Text : String) is
      Avail : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      Take  : constant Natural := Natural'Min (Avail, Text'Length);
   begin
      if Take > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append;

   procedure Append_Quoted (Buf : in out String; Len : in out Natural; Text : String) is
   begin
      Append (Buf, Len, """");
      for Ch of Text loop
         if Ch = '"' or else Ch = '\' then
            Append (Buf, Len, "\");
         end if;
         if Ch >= ' ' and then Ch <= '~' then
            Append (Buf, Len, [1 => Ch]);
         end if;
      end loop;
      Append (Buf, Len, """");
   end Append_Quoted;

   procedure Parse_Nat (Text : String; Value : out Natural; OK : out Boolean) is
      T   : constant String := Trim (Text);
      Acc : Unsigned_64 := 0;
   begin
      Value := 0;
      OK := False;
      if T'Length = 0 or else T'Length > 9 then
         return;
      end if;
      for Ch of T loop
         if Ch not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      Value := Natural (Unsigned_64'Min (Acc, Unsigned_64 (Natural'Last)));
      OK := True;
   end Parse_Nat;

   procedure Split_First (Text : String; Head_Last : out Natural; Tail_First : out Natural) is
   begin
      Head_Last := Text'Last;
      Tail_First := Text'Last + 1;
      for I in Text'Range loop
         if Text (I) = ' ' or else Text (I) = ASCII.HT then
            Head_Last := I - 1;
            Tail_First := I + 1;
            return;
         end if;
      end loop;
   end Split_First;

   function Parse_Op (Name : String) return RPC_Op is
      T : constant String := Trim (Name);
   begin
      if Same_CI (T, "list") or else Same_CI (T, "notes.list") then return Op_List;
      elsif Same_CI (T, "search") or else Same_CI (T, "notes.search") then return Op_Search;
      elsif Same_CI (T, "get") or else Same_CI (T, "notes.get") then return Op_Get;
      elsif Same_CI (T, "create") or else Same_CI (T, "notes.create") then return Op_Create;
      elsif Same_CI (T, "append") or else Same_CI (T, "notes.append") then return Op_Append;
      elsif Same_CI (T, "todos") or else Same_CI (T, "notes.todos") then return Op_Todos;
      elsif Same_CI (T, "toggle-todo") or else Same_CI (T, "notes.toggle-todo") then return Op_Toggle_Todo;
      elsif Same_CI (T, "delete") or else Same_CI (T, "notes.delete") then return Op_Delete;
      elsif Same_CI (T, "from-template") or else Same_CI (T, "notes.from-template") then return Op_From_Template;
      elsif Same_CI (T, "clear-checked") or else Same_CI (T, "notes.clear-checked") then return Op_Clear_Checked;
      end if;
      return Op_Unknown;
   end Parse_Op;

   function Find_Note_Slot (Model : M.Model_State; Id : Natural) return Natural is
   begin
      for I in 1 .. Model.Note_Total loop
         if Model.Notes (I).Id = Id then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Note_Slot;

   procedure Format_Todos_Outlet
     (Model  : M.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
   begin
      Buffer := [others => ' '];
      Length := 0;
      Append (Buffer, Length, "(Notes_Todos revision => ");
      Append (Buffer, Length, M.Format_Unsigned (Model.Todos_Revision));
      Append (Buffer, Length, " open => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (Model.Open_Todo_Total)));
      Append (Buffer, Length, " items => [");
      for I in 1 .. Model.Todo_Total loop
         exit when Length + 220 >= Buffer'Length;
         declare
            T : M.Todo_Entry renames Model.Todos (I);
         begin
            if I > 1 then
               Append (Buffer, Length, " ");
            end if;
            Append (Buffer, Length, "(Todo index => ");
            Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (I)));
            Append (Buffer, Length, " note_id => ");
            Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (T.Note_Id)));
            Append (Buffer, Length, " done => ");
            Append (Buffer, Length, (if T.Checked then "true" else "false"));
            Append (Buffer, Length, " text => ");
            Append_Quoted (Buffer, Length, M.Todo_Text (T));
            Append (Buffer, Length, " due => ");
            Append_Quoted (Buffer, Length, M.Todo_Due (T));
            Append (Buffer, Length, " source => ");
            Append_Quoted (Buffer, Length, M.Note_Title (Model.Notes (T.Note_Slot)));
            Append (Buffer, Length, ")");
         end;
      end loop;
      Append (Buffer, Length, "])");
   end Format_Todos_Outlet;

   procedure Dispatch
     (Model : in out M.Model_State;
      Op    : RPC_Op;
      Arg   : String;
      Reply : out RPC_Reply)
   is
      T : constant String := Trim (Arg);
   begin
      Reply := (others => <>);
      case Op is
         when Op_List =>
            Append (Reply.Body_Text, Reply.Body_Len, "[");
            for R in 1 .. Model.Visible_Count loop
               declare
                  N : M.Note_Record renames Model.Notes (M.Note_Slot_At_Row (Model, R));
               begin
                  if R > 1 then
                     Append (Reply.Body_Text, Reply.Body_Len, " ");
                  end if;
                  Append (Reply.Body_Text, Reply.Body_Len, "(Note id => ");
                  Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (N.Id)));
                  Append (Reply.Body_Text, Reply.Body_Len, " title => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Note_Title (N));
                  Append (Reply.Body_Text, Reply.Body_Len, " notebook => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Notebook_Label (N.Notebook));
                  Append (Reply.Body_Text, Reply.Body_Len, " open_todos => ");
                  Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (M.Note_Open_Todos (N))));
                  Append (Reply.Body_Text, Reply.Body_Len, ")");
               end;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "]");
            Reply.OK := True;

         when Op_Search =>
            M.Set_Filter (Model, T);
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok notes => " & M.Format_Unsigned (Unsigned_64 (Model.Visible_Count)) &
                    " todos => " & M.Format_Unsigned (Unsigned_64 (Model.Todo_Total)) & ")");

         when Op_Get =>
            declare
               Id   : Natural := 0;
               Ok   : Boolean := False;
               Slot : Natural := 0;
               Md   : String (1 .. 2_048);
               MLen : Natural := 0;
            begin
               if T'Length = 0 and then M.Has_Selected_Note (Model) then
                  Slot := M.Selected_Note_Slot (Model);
               else
                  Parse_Nat (T, Id, Ok);
                  if Ok then
                     Slot := Find_Note_Slot (Model, Id);
                  end if;
               end if;
               if Slot = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""note not found"")");
                  return;
               end if;
               M.Serialize_Markdown (Model.Notes (Slot), Md, MLen);
               Append (Reply.Body_Text, Reply.Body_Len, "(Note_Body id => ");
               Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (Model.Notes (Slot).Id)));
               Append (Reply.Body_Text, Reply.Body_Len, " title => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Note_Title (Model.Notes (Slot)));
               Append (Reply.Body_Text, Reply.Body_Len, " markdown => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, Md (1 .. MLen));
               Append (Reply.Body_Text, Reply.Body_Len, ")");
               Reply.OK := True;
            end;

         when Op_Create =>
            --  Format: "<notebook> <title>" or just "<title>"
            declare
               HL, TF : Natural;
               NB     : M.Notebook_Kind := M.NB_Personal;
               Created : M.Note_Count := 0;
            begin
               if T'Length = 0 then
                  M.Create_Note (Model, "Untitled Note", M.NB_Personal, "Just now", Created);
               else
                  Split_First (T, HL, TF);
                  declare
                     First : constant String := T (T'First .. HL);
                     Rest  : constant String := (if TF <= T'Last then Trim (T (TF .. T'Last)) else "");
                  begin
                     if Rest'Length > 0 and then Same_CI (First, "work") then
                        NB := M.NB_Work;
                        M.Create_Note (Model, Rest, NB, "Just now", Created);
                     elsif Rest'Length > 0 and then Same_CI (First, "ideas") then
                        NB := M.NB_Ideas;
                        M.Create_Note (Model, Rest, NB, "Just now", Created);
                     elsif Rest'Length > 0 and then Same_CI (First, "vault") then
                        NB := M.NB_Vault;
                        M.Create_Note (Model, Rest, NB, "Just now", Created);
                     elsif Rest'Length > 0 and then Same_CI (First, "personal") then
                        NB := M.NB_Personal;
                        M.Create_Note (Model, Rest, NB, "Just now", Created);
                     else
                        M.Create_Note (Model, T, M.NB_Personal, "Just now", Created);
                     end if;
                  end;
               end if;
               if Created > 0 then
                  Reply.OK := True;
                  Reply.Changed_UI := True;
                  Append (Reply.Body_Text, Reply.Body_Len,
                          "(Ok note_id => " & M.Format_Unsigned (Unsigned_64 (Model.Notes (Created).Id)) & ")");
               else
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""notebook full"")");
               end if;
            end;

         when Op_Append =>
            --  Format: "<note_id> <markdown line>"
            declare
               HL, TF : Natural;
               Id     : Natural := 0;
               Ok     : Boolean := False;
               Slot   : Natural := 0;
               Added  : Boolean := False;
            begin
               Split_First (T, HL, TF);
               if T'Length = 0 or else TF > T'Last then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected <id> <line>"")");
                  return;
               end if;
               Parse_Nat (T (T'First .. HL), Id, Ok);
               if Ok then
                  Slot := Find_Note_Slot (Model, Id);
               end if;
               if Slot = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""note not found"")");
                  return;
               end if;
               M.Append_Markdown_Line (Model, Slot, Trim (T (TF .. T'Last)), Added);
               if Added then
                  Reply.OK := True;
                  Reply.Changed_UI := True;
                  Reply.Todos_Dirty := True;
                  Append (Reply.Body_Text, Reply.Body_Len,
                          "(Ok blocks => " & M.Format_Unsigned (Unsigned_64 (Model.Notes (Slot).Block_Total)) & ")");
               else
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""note block limit reached"")");
               end if;
            end;

         when Op_Todos =>
            Format_Todos_Outlet (Model, Reply.Body_Text, Reply.Body_Len);
            Reply.OK := True;

         when Op_Toggle_Todo =>
            declare
               Idx : Natural := 0;
               Ok  : Boolean := False;
            begin
               Parse_Nat (T, Idx, Ok);
               if not Ok or else Idx not in 1 .. Model.Todo_Total then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""invalid todo index"")");
                  return;
               end if;
               M.Toggle_Todo_By_Index (Model, Idx);
               Reply.OK := True;
               Reply.Changed_UI := True;
               Reply.Todos_Dirty := True;
               Append (Reply.Body_Text, Reply.Body_Len,
                       "(Ok open_todos => " & M.Format_Unsigned (Unsigned_64 (Model.Open_Todo_Total)) & ")");
            end;

         when Op_Delete =>
            declare
               Id   : Natural := 0;
               Ok   : Boolean := False;
               Slot : Natural := 0;
            begin
               Parse_Nat (T, Id, Ok);
               if Ok then
                  Slot := Find_Note_Slot (Model, Id);
               end if;
               if Slot = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""note not found"")");
                  return;
               end if;
               M.Select_Note_By_Id (Model, Id);
               M.Delete_Selected_Note (Model);
               Reply.OK := True;
               Reply.Changed_UI := True;
               Reply.Todos_Dirty := True;
               Append (Reply.Body_Text, Reply.Body_Len, "(Ok deleted => true)");
            end;

         when Op_From_Template =>
            declare
               Tmpl    : M.Template_Kind := M.Tmpl_Grocery;
               Created : M.Note_Count := 0;
            begin
               if Same_CI (T, "grocery") or else Same_CI (T, "groceries") then
                  Tmpl := M.Tmpl_Grocery;
               elsif Same_CI (T, "meal-plan") or else Same_CI (T, "meals") or else Same_CI (T, "meal") then
                  Tmpl := M.Tmpl_Meal_Plan;
               elsif Same_CI (T, "packing") or else Same_CI (T, "travel") then
                  Tmpl := M.Tmpl_Packing;
               elsif Same_CI (T, "errands") then
                  Tmpl := M.Tmpl_Errands;
               elsif Same_CI (T, "meeting") then
                  Tmpl := M.Tmpl_Meeting;
               else
                  Append (Reply.Body_Text, Reply.Body_Len,
                          "(Refused reason => ""expected grocery|meal-plan|packing|errands|meeting"")");
                  return;
               end if;
               M.Create_From_Template (Model, Tmpl, Created);
               if Created = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""notebook full"")");
                  return;
               end if;
               Reply.OK := True;
               Reply.Changed_UI := True;
               Reply.Todos_Dirty := True;
               Append (Reply.Body_Text, Reply.Body_Len,
                       "(Ok id => " & M.Format_Unsigned (Unsigned_64 (Model.Notes (Created).Id))
                       & " template => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Template_Label (Tmpl));
               Append (Reply.Body_Text, Reply.Body_Len, ")");
            end;

         when Op_Clear_Checked =>
            declare
               Removed : Natural := 0;
            begin
               if not M.Has_Selected_Note (Model) then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""no selected note"")");
                  return;
               end if;
               M.Clear_Checked_Blocks (Model, M.Selected_Note_Slot (Model), Removed);
               Reply.OK := True;
               Reply.Changed_UI := Removed > 0;
               Reply.Todos_Dirty := Removed > 0;
               Append (Reply.Body_Text, Reply.Body_Len,
                       "(Ok removed => " & M.Format_Unsigned (Unsigned_64 (Removed)) & ")");
            end;

         when Op_Unknown =>
            Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown operation"")");
      end case;
   end Dispatch;

   procedure Execute_Command
     (Model   : in out M.Model_State;
      Command : String;
      Reply   : out RPC_Reply)
   is
      T      : constant String := Trim (Command);
      HL, TF : Natural;
   begin
      if T'Length = 0 then
         Dispatch (Model, Op_Unknown, "", Reply);
         return;
      end if;
      Split_First (T, HL, TF);
      if TF > T'Last then
         Dispatch (Model, Parse_Op (T (T'First .. HL)), "", Reply);
      else
         Dispatch (Model, Parse_Op (T (T'First .. HL)), T (TF .. T'Last), Reply);
      end if;
   end Execute_Command;

end Notes_CCL;
