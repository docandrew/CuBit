------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Config_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Settings.Transport;

package body CuBit.Settings.Inspection is
   package T renames CuBit.Settings.Transport;

   procedure Read (Through : Inspector; Key : String; Item : out Text; Result : out Outcome) is
      Status : T.Status;
   begin
      T.Get (Through.Service, Key, Item, Status);
      Result := (case Status is
                    when T.OK        => Present,
                    when T.Not_Found => Absent,
                    when T.Refused   => Denied,
                    when T.Failed    => Unavailable);
   end Read;

   procedure Write (Through : Inspector; Key : String; Item : String; Result : out Change_Outcome) is
      Status : T.Status;
   begin
      if Item'Length > Maximum_Text then
         Result := Too_Long;
         return;
      end if;
      T.Set (Through.Service, Key, Item, Status);
      Result := T.Changed (Status);
   end Write;

   procedure Delete (Through : Inspector; Key : String; Result : out Change_Outcome) is
      Status : T.Status;
   begin
      T.Delete (Through.Service, Key, Status);
      Result := T.Changed (Status);
   end Delete;

   procedure For_Each (Through : Inspector; Prefix : String; Result : out Outcome) is
      Names : Text;
      Count : Natural;
      Status : T.Status;
      First : Positive := 1;
   begin
      T.List (Through.Service, Prefix, Names, Count, Status);
      case Status is
         when T.OK        => Result := Present;
         when T.Not_Found => Result := Absent; return;
         when T.Refused   => Result := Denied; return;
         when T.Failed    => Result := Unavailable; return;
      end case;
      for I in 1 .. Names.Length loop
         if Names.Data (I) = ASCII.NUL then
            if I > First then
               Visit (Names.Data (First .. I - 1));
            end if;
            First := I + 1;
         end if;
      end loop;
   end For_Each;

   procedure Do_Inspect
     (Through : Inspector; Op : CuBit.Config_Inspection.Operation; Key : String;
      Context : CuBit.Config_Inspection.Context_ID;
      Paged : Boolean; Cursor : in out Natural;
      Value : out CuBit.Config_Inspection.Text; Result : out CuBit.Config_Inspection.Status);

   procedure Do_Inspect
     (Through : Inspector; Op : CuBit.Config_Inspection.Operation; Key : String;
      Context : CuBit.Config_Inspection.Context_ID;
      Paged : Boolean; Cursor : in out Natural;
      Value : out CuBit.Config_Inspection.Text; Result : out CuBit.Config_Inspection.Status)
   is
      use CuBit.Config_Inspection;
      package Loans renames CuBit.Memory_Loans;
      Page_Bytes : constant := 4096;
      Service : constant CuBit.Handles.Endpoint := CuBit.Handles.Services.Config.Handle (Through.Service);
      Buf : Loans.Buffer := Loans.Empty_Buffer;
      Created : Boolean := False;
      Msg : Message := NULL_MESSAGE;
   begin
      Value := (others => <>);
      Result := Invalid_Request;
      if Key'Length > CuBit.Config_Protocol.Maximum_Key or else (Op = Read_Value and Key'Length = 0) then
         Cursor := 0;
         return;
      end if;
      Msg.tag := (label => Operation'Enum_Rep (Op), length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (3) := Unsigned_64 (Context);
      if Op /= Probe then
         Loans.Create_Mapped (1, Buf, Created);
         if not Created then
            Result := Unavailable;
            Cursor := 0;
            return;
         end if;
         declare
            Buffer : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
         begin
            Buffer (1 .. Key'Length) := Key;
         end;
         Msg.words (0) := (if Paged then 1 else 0);
         Msg.words (1) := (if Paged then Unsigned_64 (Cursor) else 0);
         Msg.words (2) := Unsigned_64 (Key'Length);
         Msg.tag := Loans.Call_Lending (Service, Msg, Buf, Writable => True);
      else
         Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
      end if;
      Result := Unavailable;
      for Candidate in Status loop
         if Msg.tag.label = Status'Enum_Rep (Candidate) then
            Result := Candidate;
         end if;
      end loop;
      if Result = OK and Op /= Probe then
         if (if Paged then Msg.tag.length /= 2 else Msg.tag.length /= 1)
           or else Msg.words (0) > Maximum_Text
           or else (Paged and then Msg.words (1) > Unsigned_64 (Natural'Last))
         then
            Result := Invalid_Request;
            Cursor := 0;
         else
            declare
               Buffer : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
            begin
               Value.Length := Natural (Msg.words (0));
               Value.Data (1 .. Value.Length) := Buffer (1 .. Value.Length);
               Cursor := (if Paged then Natural (Msg.words (1)) else 0);
            end;
         end if;
      else
         Cursor := 0;
      end if;
      if Op /= Probe then
         Loans.Close (Buf);
      end if;
   end Do_Inspect;

   procedure Inspect
     (Through : Inspector; Op : CuBit.Config_Inspection.Operation; Key : String;
      Context : CuBit.Config_Inspection.Context_ID;
      Value : out CuBit.Config_Inspection.Text; Result : out CuBit.Config_Inspection.Status)
   is
      Ignore_Cursor : Natural := 0;
   begin
      Do_Inspect (Through, Op, Key, Context, Paged => False, Cursor => Ignore_Cursor,
                  Value => Value, Result => Result);
   end Inspect;

   procedure Inspect_Page
     (Through : Inspector; Key : String;
      Context : CuBit.Config_Inspection.Context_ID;
      Cursor : in out Natural;
      Value : out CuBit.Config_Inspection.Text; Result : out CuBit.Config_Inspection.Status)
   is
   begin
      Do_Inspect (Through, CuBit.Config_Inspection.List_Keys, Key, Context,
                  Paged => True, Cursor => Cursor, Value => Value, Result => Result);
   end Inspect_Page;

end CuBit.Settings.Inspection;
