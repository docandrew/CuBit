--  Linux preview stand-in for deskbar.* (no desktop.svc on host Linux).
package body CCL_Deskbar is
   function Available return Boolean is (False);

   procedure Set_Widget
     (Slot     : Natural;
      Icon     : String;
      Reading  : String;
      Ribbon   : String;
      Dot_RGB  : Interfaces.Unsigned_32;
      Success  : out Boolean;
      Why      : out CuBit.Failures.Failure)
   is
      pragma Unreferenced (Slot, Icon, Reading, Ribbon, Dot_RGB);
   begin
      Success := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Unavailable, "deskbar: the Linux preview has no desktop.svc");
   end Set_Widget;

   procedure Clear_Widget
     (Slot      : Natural;
      Clear_All : Boolean;
      Success   : out Boolean;
      Why       : out CuBit.Failures.Failure)
   is
      pragma Unreferenced (Slot, Clear_All);
   begin
      Success := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Unavailable, "deskbar: the Linux preview has no desktop.svc");
   end Clear_Widget;
end CCL_Deskbar;
