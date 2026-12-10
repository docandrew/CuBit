with Interfaces;
with CCL.Catalog;
with CCL.Host_Values;

--  authority.* (CCL.Interfaces.Authority) over the platform's CCL_Authority.
package CCL_Authority_Bindings is
   use Interfaces;

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean);

   function Handles (Binding : Unsigned_32) return Boolean;

   procedure Invoke
     (Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result);

end CCL_Authority_Bindings;
