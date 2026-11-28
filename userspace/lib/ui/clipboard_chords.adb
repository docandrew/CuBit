------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Clipboard_Chords with SPARK_Mode is
   function Command_Of (Item : Keys.Chord) return Command is
      Ctrl  : constant Boolean := Item.Modifiers (Keys.Ctrl);
      Shift : constant Boolean := Item.Modifiers (Keys.Shift);
   begin
      if Item.Modifiers (Keys.Alt) or else Item.Modifiers (Keys.Super) then
         return No_Command;
      elsif Ctrl and then (Item.Pressed = Keys.C or else Item.Pressed = Keys.Insert) then
         return Copy_Command;
      elsif (Ctrl and then Item.Pressed = Keys.X) or else
        (Shift and then not Ctrl and then Item.Pressed = Keys.Delete)
      then
         return Cut_Command;
      elsif (Ctrl and then Item.Pressed = Keys.V) or else
        (Shift and then not Ctrl and then Item.Pressed = Keys.Insert)
      then
         return Paste_Command;
      elsif Ctrl and then not Shift and then Item.Pressed = Keys.A then
         return Select_All_Command;
      end if;
      return No_Command;
   end Command_Of;

   function Ticket_Of (Item : Keys.Chord) return Ticket is
   begin
      case Command_Of (Item) is
         when Copy_Command | Cut_Command =>
            return Copy_Ticket;
         when Paste_Command =>
            return Paste_Ticket;
         when No_Command | Select_All_Command =>
            return (if Is_Activation_Key (Item) then Copy_Ticket
                    else No_Ticket);
      end case;
   end Ticket_Of;
end Clipboard_Chords;
