------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Libc_Startup - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Bootstrap_Client;
with CuBit.Launch_Envelopes;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_Process;
with System.Storage_Elements;
with Trace_ABI;

with CuBit.Libc_Log;
package body CuBit.Libc_Startup is

   package ST renames CuBit.Startup_Tables;
   package LE renames CuBit.Launch_Envelopes;
   use type ST.Capability_Kind;
   use type ST.Entry_State;
   use type ST.Decode_Result;

   Mapped_Address : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_launch_block_address";

   Current : ST.Table;
   pragma Suppress_Initialization (Current);
   Loaded : Boolean := False;

   procedure Load (Block_Length : Unsigned_64) is
      Payload : LE.Block_Length;
      First   : Positive;
      Count   : LE.Table_Count;
      Present : Boolean;
      Outcome : ST.Decode_Result;
   begin
      if Loaded or else Block_Length not in 1 .. LE.Maximum_Block_Bytes then
         return;
      end if;
      declare
         Mapped : constant LE.Block (1 .. Natural (Block_Length))
         with Import, Address => System'To_Address (Mapped_Address);
      begin
         LE.Split (Mapped, Payload, First, Count, Present);
         if not Present or else Count = 0 then
            return;
         end if;
         declare
            --  One copy (single fetch): decoded from it alone, then resolve
            --  any bootstrap handles on self-recv before sealing Loaded.
            Copy : constant ST.Bytes (1 .. Count) :=
              [for I in 1 .. Count => Mapped (First + I - 1)];
            Resolved : Boolean := False;
            Self_Idx : ST.Entry_Count;
            Self_Recv : Unsigned_64 := 0;
         begin
            ST.Decode (Copy, Current, Outcome);
            if Outcome = ST.Decoded then
               Self_Idx := ST.Find (Current, ST.To_Name (ST.Self_Recv_Text));
               if Self_Idx /= 0
                 and then Current.Entries (Self_Idx).Kind = ST.Endpoint_Recv
                 and then Current.Entries (Self_Idx).State = ST.Granted
               then
                  Self_Recv := Current.Entries (Self_Idx).Handle;
               end if;
               CuBit.Bootstrap_Client.Receive_Table (Self_Recv, Current, Resolved);
               Loaded := Resolved and then ST.Complete (Current);
            else
               Loaded := False;
            end if;
         end;
      end;
   end Load;

   function Entry_Count return Natural is (if Loaded then Natural (Current.Count) else 0);

   procedure Loaded_Table (Item : out CuBit.Startup_Tables.Table; Present : out Boolean) is
   begin
      Present := Loaded;
      Item := (if Loaded then Current else ST.Empty_Table);
   end Loaded_Table;

   function Handle_At
     (I : Positive; Kind : CuBit.Startup_Tables.Capability_Kind) return Unsigned_64 is
     (if I <= Entry_Count
         and then Current.Entries (ST.Entry_Index (I)).Kind = Kind
         and then Current.Entries (ST.Entry_Index (I)).State = ST.Granted
      then Current.Entries (ST.Entry_Index (I)).Handle else 0);

   function Granted
     (Name : String; Kind : CuBit.Startup_Tables.Capability_Kind) return Unsigned_64
   is
      Index : ST.Entry_Count;
   begin
      if not Loaded or else not ST.Valid_Name_Text (Name) then
         return 0;
      end if;
      Index := ST.Find (Current, ST.To_Name (Name));
      if Index = 0 then
         return 0;
      end if;
      return Handle_At (Positive (Index), Kind);
   end Granted;

   function Endpoint_Named (Name : String) return CuBit.Handles.Endpoint is
      Word : constant Unsigned_64 := Granted (Name, ST.Endpoint);
   begin
      return CuBit.Handles.C_ABI.To_Endpoint ((Opaque => Word));
   end Endpoint_Named;

   function Own_Recv_Handle return Unsigned_64 is
     (Granted (ST.Self_Recv_Text, ST.Endpoint_Recv));

   --  Name's text (NUL-terminated, at most Maximum_Name_Bytes), or Found
   --  False.
   procedure Name_Text (Name : System.Address; Length : out Natural; Found : out Boolean) is
      use type System.Address;
      Text : String (1 .. ST.Maximum_Name_Bytes + 1) with Import, Address => Name;
   begin
      Length := 0;
      Found := False;
      if Name = System.Null_Address then
         return;
      end if;
      for L in 0 .. ST.Maximum_Name_Bytes loop
         if Text (L + 1) = ASCII.NUL then
            Length := L;
            Found := True;
            return;
         end if;
      end loop;
   end Name_Text;

   function Startup_Trace
     (Name : System.Address) return CuBit.Handles.C_ABI.C_Trace
   is
      Length : Natural;
      Found : Boolean;
   begin
      Name_Text (Name, Length, Found);
      if not Found then
         return CuBit.Handles.C_ABI.No_C_Trace;
      end if;
      declare
         Text : constant String (1 .. Length) with Import, Address => Name;
      begin
         return (Opaque => Granted (Text, ST.Trace));
      end;
   end Startup_Trace;

   function Trace_Perform
     (Object : CuBit.Handles.C_ABI.C_Trace; Operation : Interfaces.C.unsigned)
      return Interfaces.C.unsigned
   is
      use type Interfaces.C.unsigned;
      M : aliased CuBit.Kernel_ABI.Message :=
        (Label => Unsigned_32 (Operation), Length => Trace_ABI.Request_Words, others => <>);
      Result : Unsigned_64;
   begin
      if Object.Opaque = 0
        or else not Trace_ABI.Is_Operation_Label (Unsigned_64 (Operation))
      then
         return 0;
      end if;
      --  The one Call: the kernel resolves the handle and, for its trace
      --  object, answers in M.
      Result := CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Call_Endpoint, Object.Opaque,
         Unsigned_64 (System.Storage_Elements.To_Integer (M'Address)), 0, CuBit.Kernel_ABI.Forever);
      if Result = 0 or else Result = Unsigned_64'Last
        or else M.Label /= Unsigned_32 (Operation)
        or else M.Length /= Trace_ABI.Reply_Words
        or else not Trace_ABI.Is_Outcome_Word (M.Words (Trace_ABI.Outcome_Word))
      then
         return 0;
      end if;
      return Interfaces.C.unsigned (M.Words (Trace_ABI.Outcome_Word));
   end Trace_Perform;

   function Startup_Endpoint
     (Name : System.Address) return CuBit.Handles.C_ABI.C_Endpoint
   is
      use type System.Address;
      --  The name and the NUL after it, at most.
      Text : String (1 .. ST.Maximum_Name_Bytes + 1) with Import, Address => Name;
   begin
      if Name = System.Null_Address then
         return CuBit.Handles.C_ABI.No_C_Endpoint;
      end if;
      for Length in 0 .. ST.Maximum_Name_Bytes loop
         if Text (Length + 1) = ASCII.NUL then
            return CuBit.Handles.C_ABI.To_C (Endpoint_Named (Text (1 .. Length)));
         end if;
      end loop;
      return CuBit.Handles.C_ABI.No_C_Endpoint;
   end Startup_Endpoint;

   function Startup_Self_Process return CuBit.Handles.C_ABI.C_Process is
      H : constant Unsigned_64 := Granted ("self-process", ST.Process);
   begin
      return (if H = 0 then CuBit.Handles.C_ABI.No_C_Process else (Opaque => H));
   end Startup_Self_Process;

   --  sysexits.h's EX_CONFIG, as CuBit.Startup_Check.Startup_Refused.
   Startup_Refused : constant := 78;

   --  The whole launch block's length, kept by the shared start code.
   Block_Length : Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_launch_block_length";

   procedure Require
     (Expected : System.Address; Count : Interfaces.C.unsigned_long; Program : System.Address)
   is
      use type System.Address;
      use type Interfaces.C.unsigned_long;
      Maximum_Program : constant := 256;
      --  The longest C string read, bounded: a name never exceeds the table's.
      function C_Length (Text : System.Address; Limit : Natural) return Natural is
         Bytes : constant ST.Bytes (1 .. Limit) with Import, Address => Text;
      begin
         if Text = System.Null_Address then
            return 0;
         end if;
         for I in Bytes'Range loop
            if Bytes (I) = 0 then
               return I - 1;
            end if;
         end loop;
         return Limit;
      end C_Length;

      --  The refusal is one write, so other programs' output cannot split it.
      Note_Bytes : constant := 160;
      Note : String (1 .. Maximum_Program + ST.Maximum_Name_Bytes + Note_Bytes);
      Note_Length : Natural := 0;
      procedure Put (Text : String) is
         Room : constant Natural := Natural'Min (Text'Length, Note'Length - Note_Length);
      begin
         Note (Note_Length + 1 .. Note_Length + Room) := Text (Text'First .. Text'First + Room - 1);
         Note_Length := Note_Length + Room;
      end Put;
      procedure Put (Text : System.Address; Length : Natural) is
         Bytes : constant String (1 .. Length) with Import, Address => Text;
      begin
         Put (Bytes);
      end Put;

      procedure Stop (Why : String; Name : System.Address; Name_Length : Natural) is
         Ignore : Unsigned_64;
      begin
         Put ("startup: ");
         Put (Program, C_Length (Program, Maximum_Program));
         Put (Why);
         if Name_Length > 0 then
            Put ("""");
            Put (Name, Name_Length);
            Put ("""");
         end if;
         Put ("; stopping (CAP-003 startup check)" & ASCII.LF);
         CuBit.Libc_Process.Debug_Write (Note'Address, Interfaces.C.size_t (Note_Length));
         CuBit.Libc_Log.Flush;
         loop
            Ignore := CuBit.Kernel_Calls.Call (CuBit.Kernel_ABI.Exit_Process, Startup_Refused);
         end loop;
      end Stop;

      Entries : constant Natural :=
        (if Count > Interfaces.C.unsigned_long (ST.Maximum_Entries) then ST.Maximum_Entries
         else Natural (Count));
      type Expectation_Array is array (1 .. Entries) of C_Expectation with Convention => C;
      Declared : constant Expectation_Array with Import, Address => Expected;
   begin
      Load (Block_Length);
      if not Loaded then
         Stop (": the launch block carried no valid startup table", System.Null_Address, 0);
      end if;
      for E of Declared loop
         declare
            Length : constant Natural := C_Length (E.Name, ST.Maximum_Name_Bytes);
            Name : constant String (1 .. Length) with Import, Address => E.Name;
            Index : constant ST.Entry_Count :=
              (if Length in 1 .. ST.Maximum_Name_Bytes then ST.Find (Current, ST.To_Name (Name)) else 0);
         begin
            if Index = 0 then
               Stop (": its startup table has no ", E.Name, Length);
            elsif ST.Capability_Kind'Enum_Rep (Current.Entries (Index).Kind) /= Unsigned_64 (E.Kind) then
               Stop (": its startup table has another kind of ", E.Name, Length);
            elsif ST.Need'Enum_Rep (Current.Entries (Index).Requirement) /= Unsigned_64 (E.Need) then
               Stop (": its startup table disagrees on the need of ", E.Name, Length);
            elsif E.Need = ST.Need'Enum_Rep (ST.Required)
              and then Current.Entries (Index).State /= ST.Granted
            then
               Stop (": it was not granted its required ", E.Name, Length);
            end if;
         end;
      end loop;
   end Require;

end CuBit.Libc_Startup;
