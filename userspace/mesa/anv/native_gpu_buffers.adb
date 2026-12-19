with CuBit.Messages; use CuBit.Messages;
with Native_GPU_Calls;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
package body Native_GPU_Buffers is
   function Query_Accounting
     (Endpoint : Native_GPU_Calls.C_Endpoint; Limit, Charged : access Unsigned_64)
      return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A30#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if Limit /= null then Limit.all := 0; end if;
      if Charged /= null then Charged.all := 0; end if;
      if Limit = null or else Charged = null or else Limit = Charged or else
        not Native_GPU_Calls.Present (Endpoint)
      then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        Msg.words (0) > 3 or else Msg.words (1) /= 1
      then return 4; end if;
      if Msg.words (0) /= 0 then
         if Msg.words (2) /= 0 or else Msg.words (3) /= 0 then return 4; end if;
         return Unsigned_32 (Msg.words (0));
      end if;
      if Msg.words (2) = 0 or else Msg.words (2) mod 4096 /= 0 or else
        Msg.words (3) mod 4096 /= 0 or else Msg.words (3) > Msg.words (2)
      then return 4; end if;
      Limit.all := Msg.words (2);
      Charged.all := Msg.words (3);
      return 0;
   end Query_Accounting;
   function Memory_Contract (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A20#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) then return 0; end if;
      Msg.tag := Expected;
      Msg.words := [1, 3, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        Msg.words (0) /= 0 or else Msg.words (1) /= 1 or else
        Msg.words (2) not in 1 .. 2 or else Msg.words (3) /= 0
      then return 0; end if;
      return Unsigned_32 (Msg.words (2));
   end Memory_Contract;
   function Session_Status (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A2F#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        Msg.words (0) > 3 or else Msg.words (1) /= 1 or else
        Msg.words (2) /= 0 or else Msg.words (3) /= 0
      then return 4; end if;
      return Unsigned_32 (Msg.words (0));
   end Session_Status;
   function Poll_Session_Retirement (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A2D#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) then return 5; end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        Msg.words (0) > 4 or else Msg.words (1) /= 1 or else
        Msg.words (2) /= 0 or else Msg.words (3) /= 0
      then return 5; end if;
      return Unsigned_32 (Msg.words (0));
   end Poll_Session_Retirement;
   function Close_Session (Endpoint : Native_GPU_Calls.C_Endpoint; Retired_Tag : access Unsigned_64)
      return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A2C#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if Retired_Tag /= null then Retired_Tag.all := 0; end if;
      if Retired_Tag = null or else not Native_GPU_Calls.Present (Endpoint)
      then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        Msg.words (0) > 3 or else Msg.words (1) /= 1 or else Msg.words (3) /= 0
      then return 4; end if;
      if Msg.words (0) /= 0 then
         if Msg.words (2) /= 0 then return 4; end if;
         return Unsigned_32 (Msg.words (0));
      end if;
      if Msg.words (2) = 0 then return 4; end if;
      Retired_Tag.all := Msg.words (2);
      return 0;
   end Close_Session;
   function Update_Binding
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64;
      Remove, Previous : Unsigned_32; Generation : access Unsigned_32)
      return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A28#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
      Limit : constant Unsigned_64 := 64 * 1024 * 1024;
   begin
      if Generation /= null then Generation.all := 0; end if;
      if Generation = null or else not Native_GPU_Calls.Present (Endpoint) or else
        Handle = 0 or else Remove > 1 or else Previous = Unsigned_32'Last or else
        GPU = 0 or else GPU >= 2 ** 48 or else GPU mod 4096 /= 0 or else
        Bytes = 0 or else Bytes mod 4096 /= 0 or else Bytes > Limit or else
        Offset mod 4096 /= 0 or else Offset > Limit - Bytes or else
        Bytes > 2 ** 48 - GPU then return 4; end if;
      Msg.tag := Expected;
      Msg.words :=
        [1 + Shift_Left (Unsigned_64 (Remove), 16) + Shift_Left (Unsigned_64 (Previous), 32),
         Unsigned_64 (Handle) + Shift_Left (Offset / 4096, 32), GPU, Bytes];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or else Msg.tag /= Expected or else
        (Msg.words (0) > 3 and then Msg.words (0) /= Update_Capacity) or else
        Msg.words (1) /= 1 or else Msg.words (3) /= 0
      then return 4; end if;
      if Msg.words (0) /= 0 then
         if Msg.words (2) /= 0 then return 4; end if;
         return Unsigned_32 (Msg.words (0));
      end if;
      if Msg.words (2) /= Unsigned_64 (Previous) + 1 then return 4; end if;
      Generation.all := Unsigned_32 (Msg.words (2));
      return 0;
   end Update_Binding;
   function Context_Transition
     (Endpoint : Native_GPU_Calls.C_Endpoint; Label : Unsigned_32) return Unsigned_32 is
      Expected : constant MessageTag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or Msg.tag /= Expected or
        Msg.words (0) > 3 or Msg.words (1) /= 1 or
        Msg.words (2) /= 0 or Msg.words (3) /= 0
      then return 4; end if;
      return Unsigned_32 (Msg.words (0));
   end Context_Transition;
   function Prepare_Context (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32 is
     (Context_Transition (Endpoint, 16#0A25#));
   function Register_Context (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32 is
     (Context_Transition (Endpoint, 16#0A26#));
   function Change_Offline_GPU
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64;
      Remove : Boolean)
      return Unsigned_32 is
      Expected : constant MessageTag := (label => 16#0A24#, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) or Handle = 0 or GPU = 0 or
        GPU >= 2 ** 48 or GPU mod 4096 /= 0 or Bytes = 0 or
        Bytes mod 4096 /= 0 or Bytes > 64 * 1024 * 1024 or
        Offset mod 4096 /= 0 or Offset > 64 * 1024 * 1024 - Bytes
      then return 4; end if;
      if Bytes > 2 ** 48 - GPU then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1 + (if Remove then 16#10000# else 0) +
        Shift_Left (Offset / 4096, 32), Unsigned_64 (Handle), GPU, Bytes];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or Msg.tag /= Expected or
        Msg.words (0) > 3 or Msg.words (1) /= 1 then return 4; end if;
      if Msg.words (0) = 0 then
         if Msg.words (2) /= GPU or Msg.words (3) /= Bytes then return 4; end if;
      elsif Msg.words (2) /= 0 or Msg.words (3) /= 0 then return 4;
      end if;
      return Unsigned_32 (Msg.words (0));
   end Change_Offline_GPU;
   function Bind_GPU
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64)
      return Unsigned_32 is
     (Change_Offline_GPU (Endpoint, Handle, GPU, Offset, Bytes, False));
   function Unbind_GPU
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64)
      return Unsigned_32 is
     (Change_Offline_GPU (Endpoint, Handle, GPU, Offset, Bytes, True));
   Map_Tag : constant MessageTag := (label => 16#0A23#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
   function Map_Operation
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; Offset, Bytes : Unsigned_64;
      Operation : Unsigned_32; Mapping : access Unsigned_32;
      Reference : access Unsigned_64) return Unsigned_32 is
      package HIPC renames CuBit.Handles.IPC;
      package MO renames CuBit.Handles.Memory_Objects;
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
      Carried : HIPC.Carried;
      Mem : MO.Memory;
      Deadline : Unsigned_64;
   begin
      if Mapping /= null then Mapping.all := 0; end if;
      if Reference /= null then Reference.all := 0; end if;
      if Mapping = null or Reference = null or not Native_GPU_Calls.Present (Endpoint)
        or Handle = 0 or (Operation /= 0 and Operation /= 1 and Operation /= 3)
        or Offset mod 4096 /= 0 or Bytes = 0
        or Bytes mod 4096 /= 0 or Bytes > 64 * 1024 * 1024
        or Offset > Unsigned_64'Last - Bytes then return 5; end if;
      if Native_GPU_Calls.Service_Stalled then return 5; end if;
      Msg.tag := Map_Tag;
      Msg.words := [1 + Shift_Left (Unsigned_64 (Operation), 32),
                    Unsigned_64 (Handle), Offset, Bytes];
      Deadline := Native_GPU_Calls.Call_Deadline;
      Returned := HIPC.Call_Accepting
        (Native_GPU_Calls.Target_Of (Endpoint), Msg, Deadline, Carried);
      if Returned.label = REPLY_TIMEOUT then
         Native_GPU_Calls.Note_Timeout (Map_Tag.label);
         return 5;
      end if;
      if Returned.label /= Map_Tag.label or Returned.length /= Map_Tag.length or
        Returned.protocol /= 0 or Returned.reserved /= 0 or
        Msg.tag /= Returned or Msg.words (0) > 3 or Msg.words (1) /= 1
      then
         declare
            Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Carried);
            pragma Unreferenced (Ignore_Close);
         begin null; end;
         return 5;
      end if;
      if Msg.words (0) /= 0 then
         declare
            Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Carried);
            pragma Unreferenced (Ignore_Close);
         begin null; end;
         if Msg.words (2) /= 0 or Msg.words (3) /= 0 then return 5; end if;
         return Unsigned_32 (Msg.words (0));
      end if;
      declare
         Accepted : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Carried);
         Ignore_Close : HIPC.Close_Result;
         pragma Unreferenced (Ignore_Close);
      begin
         if Accepted.OK then
            Mem := Accepted.Value;
         else
            Ignore_Close := HIPC.Close (Carried);
            Mem := MO.No_Memory;
         end if;
      end;
      if Msg.words (2) = 0 or Msg.words (2) > Unsigned_64 (Unsigned_32'Last) or
        not MO.Valid (Mem)
      then
         if MO.Valid (Mem) then
            declare
               Ignored : constant Boolean := MO.Close (Mem);
               pragma Unreferenced (Ignored);
            begin null; end;
         end if;
         return 5;
      end if;
      Mapping.all := Unsigned_32 (Msg.words (2));
      Reference.all := MO.Word_Of (Mem);
      return 0;
   end Map_Operation;
   function Map
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; Offset, Bytes : Unsigned_64;
      Writable : Unsigned_32; Mapping : access Unsigned_32;
      Reference : access Unsigned_64) return Unsigned_32 is
   begin
      -- Do not let the ordinary writable flag accidentally opt into forwarding.
      if Writable > 1 then
         if Mapping /= null then Mapping.all := 0; end if;
         if Reference /= null then Reference.all := 0; end if;
         return 5;
      end if;
      return Map_Operation (Endpoint, Handle, Offset, Bytes, Writable, Mapping, Reference);
   end Map;
   function Map_Presentation
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; Offset, Bytes : Unsigned_64;
      Mapping : access Unsigned_32; Reference : access Unsigned_64)
      return Unsigned_32 is
     (Map_Operation (Endpoint, Handle, Offset, Bytes, 3, Mapping, Reference));
   function Retire_Map
     (Endpoint : Native_GPU_Calls.C_Endpoint; Mapping : Unsigned_32) return Unsigned_32 is
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) or Mapping = 0 then return 5; end if;
      Msg.tag := Map_Tag;
      Msg.words := [1 + 2 * 2 ** 32, Unsigned_64 (Mapping), 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Map_Tag or Msg.tag /= Map_Tag or Msg.words (0) > 4 or
        Msg.words (1) /= 1 or Msg.words (2) /= 0 or Msg.words (3) /= 0
      then return 5; end if;
      return Unsigned_32 (Msg.words (0));
   end Retire_Map;
   Expected : constant MessageTag := (label => 16#0A22#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
   function Execute (Endpoint : Native_GPU_Calls.C_Endpoint; Operation, Value : Unsigned_64;
                     Result : out Unsigned_32) return Unsigned_32 is
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      Result := 0;
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Expected;
      Msg.words := [1, Operation, Value, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Expected or Msg.tag /= Expected or
        Msg.words (0) > 3 or Msg.words (1) /= 1 then return 4; end if;
      if Msg.words (0) /= 0 then
         if Msg.words (2) /= 0 or Msg.words (3) /= 0 then return 4; end if;
         return Unsigned_32 (Msg.words (0));
      end if;
      if Operation = 0 then
         if Msg.words (2) = 0 or Msg.words (2) > Unsigned_64 (Unsigned_32'Last) or
           Msg.words (3) /= Value then return 4; end if;
         Result := Unsigned_32 (Msg.words (2));
      elsif Msg.words (2) /= 0 or Msg.words (3) /= 0 then
         return 4;
      end if;
      return 0;
   end Execute;
   function Create
     (Endpoint : Native_GPU_Calls.C_Endpoint; Bytes : Unsigned_64; Handle : access Unsigned_32) return Unsigned_32 is
      ID, Status : Unsigned_32;
   begin
      if Handle = null then return 4; end if;
      Handle.all := 0;
      if Bytes = 0 or Bytes mod 4096 /= 0 or Bytes > 64 * 1024 * 1024
      then return 4; end if;
      Status := Execute (Endpoint, 0, Bytes, ID);
      if Status = 0 then Handle.all := ID; end if;
      return Status;
   end Create;
   function Close (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32) return Unsigned_32 is
      Unused : Unsigned_32;
   begin
      if Handle = 0 then return 4; end if;
      return Execute (Endpoint, 1, Unsigned_64 (Handle), Unused);
   end Close;
   function Import_Scanout
     (Endpoint : Native_GPU_Calls.C_Endpoint; Slot : Unsigned_32;
      Secret_Lo, Secret_Hi : Unsigned_64;
      Handle : access Unsigned_32; Bytes : access Unsigned_64) return Unsigned_32
   is
      Import_Tag : constant MessageTag :=
        (label => 16#0A33#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if Handle = null or else Bytes = null then return 4; end if;
      Handle.all := 0;
      Bytes.all := 0;
      if Slot > 2 or else (Secret_Lo = 0 and then Secret_Hi = 0) then return 2; end if;
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Import_Tag;
      Msg.words := [1, Unsigned_64 (Slot), Secret_Lo, Secret_Hi];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Import_Tag or else Msg.tag /= Import_Tag
        or else Msg.words (0) > 3 or else Msg.words (1) /= 1
      then
         return 4;
      end if;
      if Msg.words (0) /= 0 then
         return Unsigned_32 (Msg.words (0));
      end if;
      if Msg.words (2) = 0 or else Msg.words (2) > Unsigned_64 (Unsigned_32'Last)
        or else Msg.words (3) = 0 or else Msg.words (3) mod 4096 /= 0
      then
         return 4;
      end if;
      Handle.all := Unsigned_32 (Msg.words (2));
      Bytes.all := Msg.words (3);
      return 0;
   end Import_Scanout;

   function Export_Surface
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32;
      Width, Height : Unsigned_16; Pitch_Bytes : Unsigned_32;
      Format_Code : Unsigned_16; Tiling : Unsigned_8;
      Export_ID : access Unsigned_32;
      Token_Lo, Token_Hi : access Unsigned_64) return Unsigned_32
   is
      Export_Tag : constant MessageTag :=
        (label => 16#0A34#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
      Msg      : Message := NULL_MESSAGE;
      Returned : MessageTag;
      Status   : Unsigned_64;
      ID_Word  : Unsigned_64;
   begin
      if Export_ID /= null then Export_ID.all := 0; end if;
      if Token_Lo /= null then Token_Lo.all := 0; end if;
      if Token_Hi /= null then Token_Hi.all := 0; end if;
      if Export_ID = null or else Token_Lo = null or else Token_Hi = null then return 4; end if;
      if Handle = 0 or else Width = 0 or else Height = 0 or else Pitch_Bytes = 0 or else Tiling > 2 then
         return 2;
      end if;
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Export_Tag;
      Msg.words :=
        [1 or Shift_Left (Unsigned_64 (Handle), 32),
         Unsigned_64 (Width)
         or Shift_Left (Unsigned_64 (Height), 16)
         or Shift_Left (Unsigned_64 (Pitch_Bytes), 32),
         Unsigned_64 (Format_Code) or Shift_Left (Unsigned_64 (Tiling), 16),
         0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      Status  := Msg.words (0) and 16#FFFF_FFFF#;
      ID_Word := Shift_Right (Msg.words (0), 32);
      if Returned /= Export_Tag or else Msg.tag /= Export_Tag
        or else Status > 3 or else Msg.words (1) /= 1
      then
         return 4;
      end if;
      if Status /= 0 then
         return Unsigned_32 (Status);
      end if;
      if ID_Word = 0 or else (Msg.words (2) = 0 and then Msg.words (3) = 0) then
         return 4;
      end if;
      Export_ID.all := Unsigned_32 (ID_Word);
      Token_Lo.all  := Msg.words (2);
      Token_Hi.all  := Msg.words (3);
      return 0;
   end Export_Surface;

   function Import_Surface
     (Endpoint : Native_GPU_Calls.C_Endpoint; Export_ID : Unsigned_32;
      Token_Lo, Token_Hi : Unsigned_64;
      Handle : access Unsigned_32; Bytes, Meta : access Unsigned_64) return Unsigned_32
   is
      Import_Tag : constant MessageTag :=
        (label => 16#0A35#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
      Msg      : Message := NULL_MESSAGE;
      Returned : MessageTag;
      Status   : Unsigned_64;
      H_Word   : Unsigned_64;
   begin
      if Handle /= null then Handle.all := 0; end if;
      if Bytes /= null then Bytes.all := 0; end if;
      if Meta /= null then Meta.all := 0; end if;
      if Handle = null or else Bytes = null or else Meta = null then return 4; end if;
      if Export_ID = 0 or else (Token_Lo = 0 and then Token_Hi = 0) then return 2; end if;
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Import_Tag;
      Msg.words := [1 or Shift_Left (Unsigned_64 (Export_ID), 32), Token_Lo, Token_Hi, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      Status := Msg.words (0) and 16#FFFF_FFFF#;
      H_Word := Shift_Right (Msg.words (0), 32);
      if Returned /= Import_Tag or else Msg.tag /= Import_Tag
        or else Status > 3 or else Msg.words (1) /= 1
      then
         return 4;
      end if;
      if Status /= 0 then
         return Unsigned_32 (Status);
      end if;
      if H_Word = 0 or else Msg.words (2) = 0 or else Msg.words (2) mod 4096 /= 0 then
         return 4;
      end if;
      Handle.all := Unsigned_32 (H_Word);
      Bytes.all  := Msg.words (2);
      Meta.all   := Msg.words (3);
      return 0;
   end Import_Surface;

   function Release_Export
     (Endpoint : Native_GPU_Calls.C_Endpoint; Export_ID : Unsigned_32) return Unsigned_32
   is
      Rel_Tag : constant MessageTag :=
        (label => 16#0A36#, length => 4, protocol => 0, ipc => (others => False), reserved => 0);
      Msg      : Message := NULL_MESSAGE;
      Returned : MessageTag;
   begin
      if Export_ID = 0 then return 2; end if;
      if not Native_GPU_Calls.Present (Endpoint) then return 4; end if;
      Msg.tag := Rel_Tag;
      Msg.words := [1 or Shift_Left (Unsigned_64 (Export_ID), 32), 0, 0, 0];
      Returned := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Returned /= Rel_Tag or else Msg.tag /= Rel_Tag
        or else Msg.words (0) > 3 or else Msg.words (1) /= 1
      then
         return 4;
      end if;
      return Unsigned_32 (Msg.words (0));
   end Release_Export;
end Native_GPU_Buffers;
