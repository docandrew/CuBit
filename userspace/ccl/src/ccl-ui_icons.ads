with Interfaces;
with CCL.Host_Values;

--  The Workbench's live icon. Keep the contract independent of the graphics
--  toolkit so CCL source tools can publish it without linking a renderer.
package CCL.UI_Icons with SPARK_Mode is
   type Operation is
     (Set_Icon, Set_Size, Clear_Icon, Set_Count, Set_Percent, Unknown_Percent,
      Set_Symbol, Show_Dot, Clear_Badge, Set_Position, Set_Compact, Set_Limit,
      Set_Fill, Set_Ink, Set_Side_Ink,
      Set_Ribbon, Set_Ribbon_Fill, Set_Ribbon_Position, Clear_Ribbon,
      Set_Effect, Set_Effect_Ink, Set_Effect_Opacity);
   function Name (Op : Operation) return String is
     (case Op is
         when Set_Icon => "icon",
         when Set_Size => "icon-size",
         when Clear_Icon => "icon-clear",
         when Set_Count => "badge-count",
         when Set_Percent => "badge-percent",
         when Unknown_Percent => "badge-unknown",
         when Set_Symbol => "badge-symbol",
         when Show_Dot => "badge-dot",
         when Clear_Badge => "badge-clear",
         when Set_Position => "badge-position",
         when Set_Compact => "badge-compact",
         when Set_Limit => "badge-limit",
         when Set_Fill => "badge-fill",
         when Set_Ink => "badge-ink",
         when Set_Side_Ink => "badge-side-ink",
         when Set_Ribbon => "ribbon",
         when Set_Ribbon_Fill => "ribbon-fill",
         when Set_Ribbon_Position => "ribbon-position",
         when Clear_Ribbon => "ribbon-clear",
         when Set_Effect => "icon-effect",
         when Set_Effect_Ink => "effect-ink",
         when Set_Effect_Opacity => "effect-opacity");

   function No_Argument (Op : Operation) return Boolean is
     (Op in Clear_Icon | Unknown_Percent | Show_Dot | Clear_Badge | Clear_Ribbon);
   function Argument_Kind (Op : Operation) return CCL.Host_Values.Value_Kind is
     (if Op in Set_Icon | Set_Symbol | Set_Position | Set_Compact | Set_Ribbon | Set_Ribbon_Position | Set_Effect
      then CCL.Host_Values.Text_Value
      else CCL.Host_Values.Integer_Value);

   --  ui.* uses block 2. The label, button and output occupy 1 through 8.
   use type Interfaces.Unsigned_32;
   function Binding (Op : Operation) return Interfaces.Unsigned_32 is
     --  16#0002_0018# is reserved for ui.more-info.
     ((if Op >= Set_Ribbon then 16#0002_000A# else 16#0002_0009#) + Operation'Pos (Op));
end CCL.UI_Icons;
