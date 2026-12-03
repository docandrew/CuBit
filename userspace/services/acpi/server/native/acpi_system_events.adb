pragma Ada_2022;
with CuBit.Control_Events;
with Interfaces;
package body ACPI_System_Events with SPARK_Mode is
   package M renames CuBit.Messages;
   package P renames CuBit.Process_IDs;
   package CV renames CuBit.Control_Events;
   use type P.Process_ID, M.IPC_Flags, M.Protocol_Flags;
   use type CV.Control_Kind, CV.Event_Kind;
   use type Interfaces.Unsigned_32;
   function Classify (Publisher : P.Process_ID; Item : M.Message) return Action is
      Value : CV.Event;
   begin
      if Item.tag.label /= CV.Control_Label then
         return Not_System;
      end if;
      if Publisher /= P.No_Process or else Item.tag.protocol /= 0 or else
        Item.tag.ipc /= M.No_IPC_Flags or else Natural (Item.tag.reserved) /= 0
      then
         return Rejected;
      end if;
      Value := CV.Decode (Item.tag.label, Item.tag.length,
         Item.words (0), Item.words (1), Item.words (2));
      if Value.Kind = CV.Control then
         return (if Value.Control = CV.Stop then Stop_Requested else Ignored_Control);
      end if;
      return Rejected;
   end Classify;
end ACPI_System_Events;
