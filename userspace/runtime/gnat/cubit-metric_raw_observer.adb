pragma Ada_2022;
with CuBit.Capability_Grants;
with CuBit.Messages;
with CuBit.Metric_Raw_Validation;
package body CuBit.Metric_Raw_Observer with SPARK_Mode => Off is
   use CuBit.Messages;
   package Loans renames CuBit.Memory_Loans;
   package C renames CuBit.Capability_Grants;
   procedure Bind (Item : in out Observer; Target : CuBit.Handles.Endpoint) is
   begin
      Item.Slot := Target;
   end Bind;
   function Disabled (Item : Observer) return Boolean is (Item.Off);
   function Incarnation (Item : Observer) return CuBit.Process_IDs.Process_ID is (Item.Identity);
   procedure Query (Item : in out Observer; Cursor : Unsigned_64;
      Page : out P.Raw_Page; Written : out P.Raw_Row_Count;
      Next, Gap, Dropped : out Unsigned_64; Result : out P.Status) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Created : Boolean;
   begin
      Page := [others => [others => 0]];
      Written := 0;
      Next := Cursor;
      Gap := 0;
      Dropped := 0;
      Result := P.Unavailable;
      if Item.Off then
         return;
      end if;
      if Cursor = 0 then
         Result := P.Invalid_Request;
         return;
      end if;
      if not CuBit.Process_IDs.Is_Process (Item.Identity) then
         Item.Identity := C.Incarnation (C.Capture (Item.Slot));
      end if;
      if not C.Endpoint_Matches (Item.Slot, Item.Identity) then
         Item.Off := True;
         return;
      end if;
      if not Loans.Ready (Item.Buf) then
         Loans.Create_Mapped (1, Item.Buf, Created);
         if not Created then
            return;
         end if;
      end if;
      Msg.tag := (label => P.Operation'Enum_Rep (P.Query_Raw),
                  length => P.Message_Words, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Cursor, 0, 0, 4096];
      Tag := Loans.Call_Lending (Item.Slot, Msg, Item.Buf, Writable => True);
      if not C.Endpoint_Matches (Item.Slot, Item.Identity) or else
        Tag.label /= P.Status'Enum_Rep (P.OK) or else
        Tag.length /= P.Message_Words or else Tag.protocol /= 0 or else
        Tag.reserved /= 0 or else Msg.tag /= Tag
      then
         Item.Off := True;
         return;
      end if;
      --  Validate a private copy taken once from the shared page (SEC-025).
      declare
         Shared : P.Raw_Page with Import, Address => Item.Buf.Base;
      begin
         Page := Shared;
      end;
      if not CuBit.Metric_Raw_Validation.Valid (Page,
        Cursor, Msg.words (0), Msg.words (1), Msg.words (2))
      then
         Item.Off := True;
         Result := P.Invalid_Request;
         return;
      end if;
      Written := P.Raw_Row_Count (Msg.words (0));
      Next := Msg.words (1);
      Gap := Msg.words (2);
      Dropped := Msg.words (3);
      Result := P.OK;
   end Query;
   procedure Disconnect (Item : in out Observer; Done : out Boolean) is
   begin
      Item.Off := True;
      Loans.Close (Item.Buf);
      Done := True;
   end Disconnect;
end CuBit.Metric_Raw_Observer;
