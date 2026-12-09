with CCL.Evaluation;
with CCL.Scanner;
package body CCL.Declarations with SPARK_Mode => On is
   use type CCL.Language.Interpretation_Status;
   function Select_Format (Token : String) return Format_Selection is
   begin
      if Token = "v1" then
         return (Supported => True, Version => V1);
      else
         return (Supported => False);
      end if;
   end Select_Format;
   function Matches (Value : Symbol; Text : String) return Boolean is
     (Value.Data (1 .. Value.Length) = Text);
   function Failed (Item : Scanner) return Boolean is (Item.Error /= No_Error);
   function Diagnostic (Item : Scanner) return Diagnostic_Code is (Item.Error);
   function Position (Item : Scanner) return Positive is (Item.Cursor);

   procedure Start (Item : out Scanner; Source : String) is
   begin
      Item := (others => <>);
      if Source'Length > MAX_SOURCE then
         Item.Error := Source_Too_Long;
      else
         Item.Last := Source'Length;
         Item.Text (1 .. Item.Last) := Source;
      end if;
   end Start;

   function Next_Position (Item : Scanner) return Positive is
     (if Item.Cursor > Item.Last then Item.Cursor
      else CCL.Scanner.Next_Token_Pos (Item.Text (1 .. Item.Last), Item.Cursor));

   function At_Close (Item : Scanner) return Boolean is
      Cursor : constant Positive := Next_Position (Item);
   begin
      return Cursor <= Item.Last and then Item.Text (Cursor) = ')';
   end At_Close;

   function At_End (Item : Scanner) return Boolean is (Next_Position (Item) > Item.Last);

   procedure Expect (Item : in out Scanner; C : Character) is
      Pos : Positive;
      OK  : Boolean;
   begin
      if Failed (Item) then return; end if;
      if Item.Cursor > Item.Last then
         Item.Error := Unexpected_End;
         return;
      end if;
      Pos := Item.Cursor;
      CCL.Scanner.Expect_Char (Item.Text (1 .. Item.Last), Pos, C, OK);
      Item.Cursor := Pos;
      if not OK then
         if Pos > Item.Last then
            Item.Error := Unexpected_End;
         else
            Item.Error := Expected_Form;
         end if;
      end if;
   end Expect;

   procedure Open_Form (Item : in out Scanner) is
   begin
      Expect (Item, '(');
   end Open_Form;
   procedure Close_Form (Item : in out Scanner) is
   begin
      Expect (Item, ')');
   end Close_Form;

   procedure Read_Symbol (Item : in out Scanner; Value : out Symbol) is
      Pos   : Positive;
      First : Positive;
      Last  : Natural;
      OK    : Boolean;
   begin
      Value := (others => <>);
      if Failed (Item) then return; end if;
      if Item.Cursor > Item.Last then
         Item.Error := Expected_Form;
         return;
      end if;
      Pos := Item.Cursor;
      CCL.Scanner.Read_Symbol_Span (Item.Text (1 .. Item.Last), Pos, First, Last, OK);
      Item.Cursor := Pos;
      if not OK or else Last - First + 1 > Value.Data'Length then
         Item.Error := Expected_Form;
      else
         Value.Length := Last - First + 1;
         Value.Data (1 .. Value.Length) := Item.Text (First .. Last);
      end if;
   end Read_Symbol;

   function Source_Of (Item : Scanner; First : Positive; Last : Natural) return String is
     (if First > Last then "" else Item.Text (First .. Last));

   procedure Take_Expression (Item : in out Scanner; First : out Positive; Last : out Natural) is
      Pos      : Positive;
      Too_Deep : Boolean;
      Found    : Boolean;
   begin
      First := 1;
      Last := 0;
      if Failed (Item) or else Item.Cursor > Item.Last then return; end if;
      Pos := Item.Cursor;
      CCL.Scanner.Scan_Expression
        (Item.Text (1 .. Item.Last), Pos, CCL.Language.MAX_NESTING,
         First, Last, Too_Deep, Found);
      Item.Cursor := Pos;
      if Too_Deep then
         Item.Error := Nesting_Too_Deep;
         First := 1;
         Last := 0;
      elsif not Found then
         First := 1;
         Last := 0;
      end if;
   end Take_Expression;

   procedure Evaluate
     (Item : in out Scanner; Value : out CCL.Language.Interpretation_Result)
   is
      Pos      : Positive;
      First    : Positive := 1;
      Last     : Natural := 0;
      Too_Deep : Boolean;
      Found    : Boolean := False;
   begin
      Value := (others => <>);
      if Failed (Item) then return; end if;
      if Item.Cursor <= Item.Last then
         Pos := Item.Cursor;
         CCL.Scanner.Scan_Expression
           (Item.Text (1 .. Item.Last), Pos, CCL.Language.MAX_NESTING,
            First, Last, Too_Deep, Found);
         Item.Cursor := Pos;
         if Too_Deep then
            Item.Error := Nesting_Too_Deep;
            return;
         end if;
      end if;
      declare
         Expr_First : constant Positive := (if Found then First else Item.Cursor);
         Expr_Last  : constant Natural := (if Found then Last else 0);
      begin
         if Found then
            CCL.Evaluation.Evaluate (Item.Text (First .. Last), 1_024, Value);
         else
            CCL.Evaluation.Evaluate ("", 1_024, Value);
         end if;
         if Value.Status /= CCL.Language.Succeeded then
            Item.Error := Invalid_Expression;
            if Value.Diagnostic_Position > 0
              and then Found
              and then Value.Diagnostic_Position <= Expr_Last - Expr_First + 2
            then
               Item.Cursor := Expr_First + Value.Diagnostic_Position - 1;
            end if;
         end if;
      end;
   end Evaluate;
end CCL.Declarations;
