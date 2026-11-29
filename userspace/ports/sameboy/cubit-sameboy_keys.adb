pragma Ada_2022;

package body CuBit.SameBoy_Keys with SPARK_Mode is

   function Bound (Code : CuBit.Keys.Key) return Binding is
     (case Code is
         when CuBit.Keys.Up     => (Is_Pad => True, Key => Up),
         when CuBit.Keys.Down   => (Is_Pad => True, Key => Down),
         when CuBit.Keys.Left   => (Is_Pad => True, Key => Left),
         when CuBit.Keys.Right  => (Is_Pad => True, Key => Right),
         when CuBit.Keys.Z      => (Is_Pad => True, Key => B),
         when CuBit.Keys.X      => (Is_Pad => True, Key => A),
         when CuBit.Keys.Tab    => (Is_Pad => True, Key => Select_Button),
         when CuBit.Keys.Enter  => (Is_Pad => True, Key => Start),
         when CuBit.Keys.Escape => (Is_Pad => False, Action => Quit),
         when CuBit.Keys.P      => (Is_Pad => False, Action => Toggle_Pause),
         when CuBit.Keys.F2     => (Is_Pad => False, Action => Next_Rom),
         when CuBit.Keys.F5     => (Is_Pad => False, Action => Reset),
         when CuBit.Keys.F8     => (Is_Pad => False, Action => Toggle_Mute),
         when CuBit.Keys.F9     => (Is_Pad => False, Action => Quieter),
         when CuBit.Keys.F10    => (Is_Pad => False, Action => Louder),
         when others            => (Is_Pad => False, Action => No_Command));

   procedure Note (Held : in out Held_Keys; Code : CuBit.Keys.Key;
                   Down : Boolean; First_Press : out Boolean) is
   begin
      First_Press := Down and then not Held (Code);
      Held (Code) := Down;
   end Note;

end CuBit.SameBoy_Keys;
