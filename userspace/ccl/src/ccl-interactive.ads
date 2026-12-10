--  CCL.Interactive: paren-light pipeline syntax (|>), typed @path literals,
--  schema-defaulted fs.* forms, and reliable UNIX-like interactive verb
--  lowering into canonical, statically type-checked Lisp CCL.
--
--  Every lowered string is valid canonical CCL checked by CCL.Language before
--  evaluation — never a separate untyped shell dialect.
package CCL.Interactive with SPARK_Mode => On is
   Maximum_Output : constant := 8_192;

   --  Lower interactive console input into canonical Lisp CCL.
   --  * Has_Here: True when "here" is already bound in the session; when False,
   --    relative path commands fall back to (fs.home) instead of failing with
   --    "Unknown name here".
   --  * Basic_Mode: True when the console is currently in BASIC notation;
   --    plain BASIC statements without |> or interactive verbs pass through
   --    untouched so CCL.Language.Views handles them.
   function Lower
     (Input      : String;
      Has_Here   : Boolean := False;
      Basic_Mode : Boolean := False) return String;
end CCL.Interactive;
