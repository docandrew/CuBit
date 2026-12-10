--  CCL.Console_Prelude: declarative, inspectable typed CCL Console Prelude
--  aliases (PowerShell / Nushell style).
--
--  Separates interactive aliases (ls, cd, pwd, cat, grep, lines, head, tail,
--  count, ps, logs, build, run, ...) cleanly from CCL's pure syntax rules
--  (|> data-last threading, paren-light calls, and @path literals in
--  CCL.Interactive). Every alias expands deterministically to valid,
--  statically type-checked canonical CCL.
package CCL.Console_Prelude with SPARK_Mode => On is
   Maximum_Output : constant := 8_192;

   --  Whether Name is a Prelude alias (with or without leading ':').
   function Is_Alias (Name : String) return Boolean;

   --  Expand a standalone / first-stage Prelude alias call (Cmd + trimmed Rest)
   --  into canonical typed CCL. Matched = False when Cmd is not a Prelude
   --  alias.
   procedure Expand_Leading
     (Cmd      : String;
      Rest     : String;
      Has_Here : Boolean;
      Result   : out String;
      Length   : out Natural;
      Matched  : out Boolean)
   with Pre => Result'First = 1;

   --  Expand a pipeline-stage Prelude alias (`Prev |> Cmd Rest`) into
   --  canonical typed CCL. Matched = False when Cmd is not a pipeline Prelude
   --  alias.
   procedure Expand_Pipe_Stage
     (Prev    : String;
      Cmd     : String;
      Rest    : String;
      Result  : out String;
      Length  : out Natural;
      Matched : out Boolean)
   with Pre => Result'First = 1;

   --  Typed @path / relative path helpers shared with CCL.Interactive.
   function Quote (Raw : String) return String;
   function Place_Expr (Raw : String; Has_Here : Boolean) return String;
   function Child_Expr (Raw : String; Has_Here : Boolean) return String;

   --  Human-readable summary of all Console Prelude aliases and their typed
   --  CCL expansions (shown by :prelude / :aliases).
   function Summary return String;
end CCL.Console_Prelude;
