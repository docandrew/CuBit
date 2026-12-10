------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Filesystems;
with CuBit.Messages; use CuBit.Messages;
with SPARKTLSCrypto.Hashing.SHA256;

package body CuSSH_Remote_Edit is

   package FS renames CuBit.Filesystems;
   use type FS.Open_Options;

   Loan_Pages   : constant Unsigned_64 := 64;  --  256 KiB IPC loan buffer
   Stage_Prefix : constant String := "@nvme:0/Documents/CuSSH/";

   procedure Initialize
     (M      : in out Manager;
      FS_EP  : in     CuBit.Handles.Endpoint;
      Has_FS : in     Boolean)
   is
      Loan_OK : Boolean;
   begin
      M.FS_Ready := False;
      M.FS_EP := FS_EP;
      M.Watches := [others => <>];
      if not Has_FS then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (Loan_Pages, M.Loan, Loan_OK);
      if Loan_OK then
         M.FS_Ready := True;
      end if;
   end Initialize;

   function FS_Call_Lent
     (M        : in out Manager;
      Req      : in out Message;
      Writable : Boolean) return Unsigned_32
   is
   begin
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (M.FS_EP, Req, M.Loan, Writable => Writable,
         Deadline => CuBit.Messages.Wait_Forever);
      return Req.tag.label;
   end FS_Call_Lent;

   function FS_Call (M : in out Manager; Req : in out Message) return Unsigned_32 is
   begin
      Req.tag := capCall (M.FS_EP, Req, CuBit.Messages.Wait_Forever);
      return Req.tag.label;
   end FS_Call;

   procedure Ensure_Dir (M : in out Manager; Path : String) is
      Req : Message :=
        (tag          => (label => FS.OP_MKDIR, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0],
         senderDomain => <>);
      Lbl : Unsigned_32;
      pragma Unreferenced (Lbl);
   begin
      if not M.FS_Ready or else Path'Length = 0 or else Path'Length > 512 then
         return;
      end if;
      declare
         View : String (1 .. Path'Length) with Import, Address => M.Loan.Base;
      begin
         View := Path;
      end;
      Lbl := FS_Call_Lent (M, Req, Writable => False);
   end Ensure_Dir;

   procedure Write_Local_File
     (M    : in out Manager;
      Path : String;
      Data : Byte_Seq;
      OK   : out Boolean)
   is
      Req : Message;
      Lbl : Unsigned_32;
      FD  : FS.File_Handle;
      Ign : Unsigned_32;
      pragma Unreferenced (Ign);
   begin
      OK := False;
      if not M.FS_Ready or else Path'Length = 0 or else Path'Length > 512
        or else Data'Length > Max_Edit_Bytes
      then
         return;
      end if;

      Ensure_Dir (M, "@nvme:0/Documents");
      Ensure_Dir (M, "@nvme:0/Documents/CuSSH");

      declare
         View : String (1 .. Path'Length) with Import, Address => M.Loan.Base;
      begin
         View := Path;
      end;
      Req := FS.Open_Request
        (Path'Length, FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
      Lbl := FS_Call_Lent (M, Req, Writable => False);
      if Lbl /= FS.REPLY_OK then
         return;
      end if;
      FD := FS.File_Handle (Req.words (0));

      if Data'Length > 0 then
         declare
            View : Byte_Seq (0 .. Data'Length - 1) with Import, Address => M.Loan.Base;
         begin
            for I in N32 range 0 .. Data'Length - 1 loop
               View (I) := Data (Data'First + I);
            end loop;
         end;
         Req := FS.Write_Request (FD, Unsigned_64 (Data'Length));
         Lbl := FS_Call_Lent (M, Req, Writable => False);
         if Lbl /= FS.REPLY_OK then
            Req := FS.Close_Request (FD);
            Ign := FS_Call (M, Req);
            return;
         end if;
      end if;

      Req := FS.Flush_Request (FD);
      Ign := FS_Call (M, Req);
      Req := FS.Close_Request (FD);
      Ign := FS_Call (M, Req);
      OK := True;
   end Write_Local_File;

   procedure Read_Local_File
     (M       : in out Manager;
      Path    : String;
      Out_Buf : out Byte_Seq;
      Out_Len : out N32;
      OK      : out Boolean)
   is
      Req   : Message;
      Lbl   : Unsigned_32;
      FD    : FS.File_Handle;
      Ign   : Unsigned_32;
      pragma Unreferenced (Ign);
      Max_N : constant N32 := N32'Min (Out_Buf'Length, Max_Edit_Bytes);
   begin
      Out_Len := 0;
      OK := False;
      if not M.FS_Ready or else Path'Length = 0 or else Path'Length > 512 then
         return;
      end if;

      declare
         View : String (1 .. Path'Length) with Import, Address => M.Loan.Base;
      begin
         View := Path;
      end;
      Req := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Lbl := FS_Call_Lent (M, Req, Writable => False);
      if Lbl /= FS.REPLY_OK then
         return;
      end if;
      FD := FS.File_Handle (Req.words (0));

      Req := FS.Read_Request (FD, Unsigned_64 (Max_N));
      Lbl := FS_Call_Lent (M, Req, Writable => True);
      if Lbl = FS.REPLY_OK then
         declare
            Got : constant N32 := N32'Min (N32 (Req.words (0)), Max_N);
         begin
            if Got > 0 then
               declare
                  View : Byte_Seq (0 .. Got - 1) with Import, Address => M.Loan.Base;
               begin
                  for I in N32 range 0 .. Got - 1 loop
                     Out_Buf (Out_Buf'First + I) := View (I);
                  end loop;
               end;
            end if;
            Out_Len := Got;
            OK := True;
         end;
      end if;

      Req := FS.Close_Request (FD);
      Ign := FS_Call (M, Req);
   end Read_Local_File;

   function Basename (Path : String) return String is
      Start : Positive := Path'First;
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            Start := (if I < Path'Last then I + 1 else Path'First);
            exit;
         end if;
      end loop;
      if Start > Path'Last or else Path (Start .. Path'Last)'Length = 0 then
         return "remote.txt";
      end if;
      return Path (Start .. Path'Last);
   end Basename;

   procedure Make_Local_Path
     (Remote_Path : String;
      Local_Out   : out String;
      Local_Len   : out Natural)
   is
      Full : constant String := Stage_Prefix & Basename (Remote_Path);
      N    : constant Natural := Natural'Min (Full'Length, Local_Out'Length);
   begin
      Local_Out := [others => ' '];
      Local_Out (Local_Out'First .. Local_Out'First + N - 1) :=
        Full (Full'First .. Full'First + N - 1);
      Local_Len := N;
   end Make_Local_Path;

   procedure Save_Download
     (M           : in out Manager;
      Remote_Path : in     String;
      Data        : in     Byte_Seq;
      Local_Out   : out    String;
      Local_Len   : out    Natural;
      OK          : out    Boolean)
   is
   begin
      Make_Local_Path (Remote_Path, Local_Out, Local_Len);
      Write_Local_File (M, Local_Out (Local_Out'First .. Local_Out'First + Local_Len - 1), Data, OK);
   end Save_Download;

   procedure Stage_For_Edit
     (M           : in out Manager;
      Remote_Path : in     String;
      Data        : in     Byte_Seq;
      Local_Out   : out    String;
      Local_Len   : out    Natural;
      OK          : out    Boolean)
   is
      Digest : Bytes_32 := [others => 0];
      Slot   : Natural := 0;
   begin
      Save_Download (M, Remote_Path, Data, Local_Out, Local_Len, OK);
      if not OK then
         return;
      end if;

      if Data'Length > 0 then
         SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Data);
      end if;

      for I in M.Watches'Range loop
         if M.Watches (I).Active
           and then M.Watches (I).Remote_Len = Remote_Path'Length
           and then M.Watches (I).Remote_Path (1 .. M.Watches (I).Remote_Len) = Remote_Path
         then
            Slot := I;
            exit;
         elsif not M.Watches (I).Active and then Slot = 0 then
            Slot := I;
         end if;
      end loop;
      if Slot = 0 then
         Slot := 1;
      end if;

      declare
         W  : Watched_File renames M.Watches (Slot);
         RN : constant Natural := Natural'Min (Remote_Path'Length, W.Remote_Path'Length);
         LN : constant Natural := Natural'Min (Local_Len, W.Local_Path'Length);
      begin
         W := (others => <>);
         W.Active := True;
         W.Remote_Path (1 .. RN) := Remote_Path (Remote_Path'First .. Remote_Path'First + RN - 1);
         W.Remote_Len := RN;
         W.Local_Path (1 .. LN) := Local_Out (Local_Out'First .. Local_Out'First + LN - 1);
         W.Local_Len := LN;
         W.Last_Digest := Digest;
         W.Last_Size := Data'Length;
      end;
   end Stage_For_Edit;

   procedure Poll_Modified
     (M          : in out Manager;
      Remote_Out : out    String;
      Remote_Len : out    Natural;
      Out_Data   : out    Byte_Seq;
      Out_Len    : out    N32;
      Changed    : out    Boolean)
   is
      Read_OK : Boolean;
      Digest  : Bytes_32;
   begin
      Remote_Out := [others => ' '];
      Remote_Len := 0;
      Out_Len := 0;
      Changed := False;
      if not M.FS_Ready then
         return;
      end if;

      for I in M.Watches'Range loop
         if M.Watches (I).Active then
            Read_Local_File
              (M, M.Watches (I).Local_Path (1 .. M.Watches (I).Local_Len),
               Out_Data, Out_Len, Read_OK);
            if Read_OK then
               Digest := [others => 0];
               if Out_Len > 0 then
                  SPARKTLSCrypto.Hashing.SHA256.Hash
                    (Digest, Out_Data (Out_Data'First .. Out_Data'First + Out_Len - 1));
               end if;
               if Out_Len /= M.Watches (I).Last_Size or else Digest /= M.Watches (I).Last_Digest then
                  M.Watches (I).Last_Digest := Digest;
                  M.Watches (I).Last_Size := Out_Len;
                  declare
                     RN : constant Natural :=
                       Natural'Min (M.Watches (I).Remote_Len, Remote_Out'Length);
                  begin
                     Remote_Out (Remote_Out'First .. Remote_Out'First + RN - 1) :=
                       M.Watches (I).Remote_Path (1 .. RN);
                     Remote_Len := RN;
                  end;
                  Changed := True;
                  return;
               end if;
            end if;
         end if;
      end loop;
   end Poll_Modified;

   function Active_Count (M : Manager) return Natural is
      N : Natural := 0;
   begin
      for W of M.Watches loop
         if W.Active then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Active_Count;

   Recent_Hosts_Path : constant String := Stage_Prefix & "recent_hosts.txt";

   procedure Load_Recent_Hosts
     (M        : in out Manager;
      Text_Out : out    String;
      Text_Len : out    Natural;
      OK       : out    Boolean)
   is
      Buf : Byte_Seq (0 .. N32 (Natural'Min (Text_Out'Length, 2048)) - 1) := [others => 0];
      Got : N32 := 0;
   begin
      Text_Out := [others => ' '];
      Text_Len := 0;
      OK := False;
      if Text_Out'Length = 0 then
         return;
      end if;
      Read_Local_File (M, Recent_Hosts_Path, Buf, Got, OK);
      if OK and then Got > 0 then
         declare
            N : constant Natural := Natural'Min (Natural (Got), Text_Out'Length);
         begin
            for I in 0 .. N - 1 loop
               Text_Out (Text_Out'First + I) := Character'Val (Natural (Buf (N32 (I))));
            end loop;
            Text_Len := N;
         end;
      end if;
   end Load_Recent_Hosts;

   procedure Save_Recent_Hosts
     (M    : in out Manager;
      Text : in     String;
      OK   : out    Boolean)
   is
      N : constant Natural := Natural'Min (Text'Length, 2048);
   begin
      OK := False;
      if N = 0 then
         return;
      end if;
      declare
         Buf : Byte_Seq (0 .. N32 (N) - 1);
      begin
         for I in 0 .. N - 1 loop
            Buf (N32 (I)) := Byte (Character'Pos (Text (Text'First + I)));
         end loop;
         Write_Local_File (M, Recent_Hosts_Path, Buf, OK);
      end;
   end Save_Recent_Hosts;

end CuSSH_Remote_Edit;
