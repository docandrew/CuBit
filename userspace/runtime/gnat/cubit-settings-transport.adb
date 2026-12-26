------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Futex_Locks;
with CuBit.Memory_Loans;
with CuBit.Config_Protocol;
with CuBit.Handles;

package body CuBit.Settings.Transport is
   package CP renames CuBit.Config_Protocol;
   package Loans renames CuBit.Memory_Loans;

   --  Config's data labels (CuBit.Config_Protocol.Operation, services/
   --  config) and replies.
   Get_Label    : constant Unsigned_32 := 16#0600#;
   Set_Label    : constant Unsigned_32 := 16#0601#;
   Delete_Label : constant Unsigned_32 := 16#0602#;
   List_Label   : constant Unsigned_32 := 16#0603#;
   Reply_OK       : constant Unsigned_32 := 16#F000#;
   Reply_Denied   : constant Unsigned_32 := 16#F007#;
   Reply_Missing  : constant Unsigned_32 := 16#F060#;
   --  List answers at most this many keys.
   Maximum_Names : constant := 256;

   Buffer_Pages : constant := 2;
   Buf : Loans.Buffer := Loans.Empty_Buffer;
   --  Serializes access to the process-global CAP_MEMORY loan buffer across
   --  main and background worker threads (e.g., Desktop_Startup_Assets vs
   --  Desktop_Config_Sync).
   Transport_Lock : CuBit.Futex_Locks.Mutex;

   --  Allocate the reusable CAP_MEMORY buffer once.
   procedure Ensure_Buf;
   procedure Ensure_Buf is
      OK : Boolean;
   begin
      if Loans.Ready (Buf) then
         return;
      end if;
      Loans.Create_Mapped (Buffer_Pages, Buf, OK);
   end Ensure_Buf;

   function Status_Of (Label : Unsigned_32) return Status is
     (if Label = Reply_OK then OK
      elsif Label = Reply_Missing then Not_Found
      elsif Label = Reply_Denied then Refused
      else Failed);

   procedure Put (At_Offset : Natural; Item : String);
   procedure Put (At_Offset : Natural; Item : String) is
      Bytes : String (1 .. At_Offset + Item'Length) with Import, Address => Buf.Base;
   begin
      Bytes (At_Offset + 1 .. At_Offset + Item'Length) := Item;
   end Put;

   function Call (Through : Endpoint; Label : Unsigned_32; Key_Length, Value_Length : Natural)
     return Message;
   function Call (Through : Endpoint; Label : Unsigned_32; Key_Length, Value_Length : Natural)
     return Message
   is
      Msg : Message := NULL_MESSAGE;
   begin
      Msg.tag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0, 0, Unsigned_64 (Key_Length), Unsigned_64 (Value_Length)];
      Msg.tag := Loans.Call_Lending
        (CuBit.Handles.Services.Config.Handle (Through), Msg, Buf,
         Writable => Label in Get_Label | List_Label);
      return Msg;
   end Call;

   procedure Get (Through : Endpoint; Key : String; Value : out Text; Result : out Status) is
      Reply : Message;
   begin
      Value := (others => <>);
      Result := Failed;
      if Key'Length not in 1 .. CP.Maximum_Key then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Transport_Lock);
      begin
         Ensure_Buf;
         if Loans.Ready (Buf) then
            Put (0, Key);
            Reply := Call (Through, Get_Label, Key'Length, 0);
            Result := Status_Of (Reply.tag.label);
            if Result = OK then
               if Reply.tag.length /= 1 or else Reply.words (0) > CP.Maximum_Value then
                  Result := Failed;
               else
                  declare
                     Bytes : constant String (1 .. Natural (Reply.words (0)))
                       with Import, Address => Buf.Base;
                  begin
                     Value.Length := Bytes'Length;
                     Value.Data (1 .. Bytes'Length) := Bytes;
                  end;
               end if;
            end if;
         end if;
      exception
         when others =>
            CuBit.Futex_Locks.Unlock (Transport_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Transport_Lock);
   end Get;

   procedure Set (Through : Endpoint; Key : String; Value : String; Result : out Status) is
   begin
      Result := Failed;
      if Key'Length not in 1 .. CP.Maximum_Key or else Value'Length > CP.Maximum_Value then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Transport_Lock);
      begin
         Ensure_Buf;
         if Loans.Ready (Buf) then
            Put (0, Key);
            Put (Key'Length, Value);
            Result := Status_Of (Call (Through, Set_Label, Key'Length, Value'Length).tag.label);
         end if;
      exception
         when others =>
            CuBit.Futex_Locks.Unlock (Transport_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Transport_Lock);
   end Set;

   procedure Delete (Through : Endpoint; Key : String; Result : out Status) is
   begin
      Result := Failed;
      if Key'Length not in 1 .. CP.Maximum_Key then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Transport_Lock);
      begin
         Ensure_Buf;
         if Loans.Ready (Buf) then
            Put (0, Key);
            Result := Status_Of (Call (Through, Delete_Label, Key'Length, 0).tag.label);
         end if;
      exception
         when others =>
            CuBit.Futex_Locks.Unlock (Transport_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Transport_Lock);
   end Delete;

   procedure List (Through : Endpoint; Prefix : String; Names : out Text; Count : out Natural;
                   Result : out Status)
   is
      Reply : Message;
   begin
      Names := (others => <>);
      Count := 0;
      Result := Failed;
      if Prefix'Length > CP.Maximum_Key then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Transport_Lock);
      begin
         Ensure_Buf;
         if Loans.Ready (Buf) then
            Put (0, Prefix);
            Reply := Call (Through, List_Label, Prefix'Length, 0);
            Result := Status_Of (Reply.tag.label);
            if Result = OK then
               if Reply.tag.length /= 1 or else Reply.words (0) > Maximum_Names then
                  Result := Failed;
               else
                  Count := Natural (Reply.words (0));
                  --  Count NUL-terminated names, within the value's room.
                  declare
                     Bytes : constant String (1 .. CP.Maximum_Value)
                       with Import, Address => Buf.Base;
                     Seen : Natural := 0;
                     Last : Natural := 0;
                  begin
                     while Seen < Count and then Last < Bytes'Last loop
                        Last := Last + 1;
                        if Bytes (Last) = ASCII.NUL then
                           Seen := Seen + 1;
                        end if;
                     end loop;
                     Names.Length := Last;
                     Names.Data (1 .. Last) := Bytes (1 .. Last);
                     Count := Seen;
                  end;
               end if;
            end if;
         end if;
      exception
         when others =>
            CuBit.Futex_Locks.Unlock (Transport_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Transport_Lock);
   end List;

end CuBit.Settings.Transport;
