------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  System Broker File Picker ("Powerbox") IPC protocol (CTX-001, Slice 4).
--
--  @description
--  Allows an application in any Trust Domain (e.g. Web, Work, Personal) to
--  ask the trusted System-domain file picker for ONE user-chosen file without
--  ever receiving directory-browsing authority outside its Domain_Ceiling.
--
--  Calls:
--  - Op_Pick_Open:
--      words(0) = Pick_Flags (bit 0 = Request_Write for same-domain picks)
--      words(1) = Filter_Length (0 .. Max_Filter_Bytes; optional offered page)
--      Reply (deferred until user chooses or cancels):
--        * Reply_Pick_Snapshot: words(0) = Byte_Length, words(1) = Name_Len,
--          plus 1 carried READ-ONLY CAP_MEMORY handle containing the chosen
--          file's immutable snapshot (cross-domain safe; app never sees the
--          source directory).
--        * Reply_Pick_Path: words(0) = Path_Len (written into caller's
--          offered writable buffer, only when same-domain).
--        * Reply_Pick_Cancelled / Reply_Pick_Denied / Reply_Pick_Busy.
--  - Op_Pick_Headless_Select (System-domain admin/test hook for automated KVM
--    tests): pre-selects a path and confirmation flags for the next pick.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.File_Picker_Protocol with
   Pure,
   SPARK_Mode => On
is
   Service_Role : constant Unsigned_64 := 53;

   Op_Pick_Open            : constant Unsigned_32 := 16#0000_D301#;
   Op_Pick_Cancel          : constant Unsigned_32 := 16#0000_D302#;
   Op_Pick_Headless_Select : constant Unsigned_32 := 16#0000_D30F#;

   Reply_Pick_Snapshot  : constant Unsigned_32 := 16#0000_D3F0#;
   Reply_Pick_Path      : constant Unsigned_32 := 16#0000_D3F1#;
   Reply_Pick_Cancelled : constant Unsigned_32 := 16#0000_D3F2#;
   Reply_Pick_Denied    : constant Unsigned_32 := 16#0000_D3F3#;
   Reply_Pick_Busy      : constant Unsigned_32 := 16#0000_D3F4#;
   Reply_Pick_Error     : constant Unsigned_32 := 16#0000_D3F5#;
   Reply_Pick_Paths     : constant Unsigned_32 := 16#0000_D3F6#;

   type Pick_Flags is mod 2 ** 64;
   Pick_Read_Only           : constant Pick_Flags := 0;
   Pick_Request_Write       : constant Pick_Flags := 1;
   Pick_Mode_Folder         : constant Pick_Flags := 2;
   Pick_Mode_File_Or_Folder : constant Pick_Flags := 4;
   Pick_Mode_Save           : constant Pick_Flags := 8;
   Pick_Multi_Select        : constant Pick_Flags := 16;
   Pick_Interactive         : constant Pick_Flags := 32;
   Pick_Want_Snapshot       : constant Pick_Flags := 64;

   --  Bit flags returned in Reply_Pick_Path words(1).
   Result_Flag_RW     : constant Unsigned_64 := 1;
   Result_Flag_Folder : constant Unsigned_64 := 2;

   Loan_Bytes             : constant := 4_096;
   Interactive_Loan_Pages : constant := 4;
   Interactive_Loan_Bytes : constant := Interactive_Loan_Pages * 4_096;

   Max_Filter_Bytes   : constant := 128;
   Max_Path_Bytes     : constant := 256;
   Max_Name_Bytes     : constant := 128;
   Max_Snapshot_Bytes : constant := 16 * 1024 * 1024;  --  16 MiB cap per pick

end CuBit.File_Picker_Protocol;
