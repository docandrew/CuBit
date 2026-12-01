------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Lines - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interrupt_Binding_ABI;
with CuBit.Handles.Kernel;
with CuBit.Messages;

package body CuBit.Handles.Lines is

   package K renames CuBit.Handles.Kernel;
   package IB renames Interrupt_Binding_ABI;

   function Route_Call
     (Lines : Interrupt; Vector, Owner, Route_Word, Auth : Unsigned_64) return Unsigned_64;
   function Route_Call
     (Lines : Interrupt; Vector, Owner, Route_Word, Auth : Unsigned_64) return Unsigned_64
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := IB.Route_Line_Label;
      Msg.tag.length := 4;
      Msg.words := [Vector, Owner, Route_Word, Auth];
      Result := K.Call_Registers (K.Word (Lines), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= IB.Route_Line_Label
      then
         return LA.Outcome_Word (LA.No_Line_Authority);
      end if;
      return Msg.words (0);
   end Route_Call;

   function Route
     (Vector    : LA.Line_Vector;
      Owner     : Process_ID;
      CPU       : LA.Route_CPU;
      Trigger   : LA.Trigger_Mode;
      Polarity  : LA.Pin_Polarity;
      Authority : Process;
      Lines     : Interrupt) return LA.Route_Outcome
   is
      Answer : constant Unsigned_64 :=
        Route_Call (Lines, Unsigned_64 (Vector), CuBit.Process_IDs.To_Word (Owner),
                    LA.Route_Word (CPU, Trigger, Polarity), K.Word (Authority));
   begin
      --  The kernel answers with an outcome word; anything else is no route.
      return (if LA.Is_Outcome_Word (Answer) then LA.To_Outcome (Answer)
              else LA.No_Line_Authority);
   end Route;

   function Acknowledge (Line : Interrupt; Vector : LA.Line_Vector) return Acknowledgement is
      Answer : constant Unsigned_64 :=
        Route_Call (Line, Unsigned_64 (Vector), LA.No_Owner_Word,
                    LA.Route_Acknowledge, LA.No_Authority_Word);
   begin
      if LA.Is_Acknowledged (Answer) then
         return (Accepted => True, Delivered => LA.Count_Of (Answer));
      end if;
      --  A refusal is an outcome word; anything else is no line authority.
      return (Accepted => False,
              Why => (if LA.Is_Outcome_Word (Answer) then LA.To_Outcome (Answer)
                      else LA.No_Line_Authority));
   end Acknowledge;

end CuBit.Handles.Lines;
