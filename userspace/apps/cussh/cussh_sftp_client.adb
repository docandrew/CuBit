------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with SSH_Wire; use SSH_Wire;

package body CuSSH_SFTP_Client is

   procedure Free_Dirs is new Ada.Unchecked_Deallocation (Dir_Entry_Array, Dir_Array_Access);
   procedure Free_Xfer is new Ada.Unchecked_Deallocation (Transfer_Buf, Transfer_Buf_Access);
   procedure Free_RX   is new Ada.Unchecked_Deallocation (RX_Buf, RX_Buf_Access);

   procedure Initialize (C : in out Client) is
   begin
      if C.Entries = null then
         C.Entries := new Dir_Entry_Array;
      end if;
      if C.Staging_Entries = null then
         C.Staging_Entries := new Dir_Entry_Array;
      end if;
      if C.Xfer_Buf = null then
         C.Xfer_Buf := new Byte_Seq'(0 .. Max_Transfer_Bytes - 1 => 0);
      end if;
      if C.RX = null then
         C.RX := new Byte_Seq'(0 .. 131_071 => 0);
      end if;
      C.Ready := False;
      C.Channel := SSH_Session.No_Channel;
      C.State := Op_Idle;
      C.Entry_Count := 0;
      C.Staging_Count := 0;
      C.Cur_Dir_Len := 0;
      C.RX_Len := 0;
   end Initialize;

   procedure Shutdown (C : in out Client) is
   begin
      if C.Entries /= null then
         Free_Dirs (C.Entries);
      end if;
      if C.Staging_Entries /= null then
         Free_Dirs (C.Staging_Entries);
      end if;
      if C.Xfer_Buf /= null then
         Free_Xfer (C.Xfer_Buf);
      end if;
      if C.RX /= null then
         Free_RX (C.RX);
      end if;
      C.Ready := False;
      C.Channel := SSH_Session.No_Channel;
      C.State := Op_Idle;
      C.RX_Len := 0;
   end Shutdown;

   function Next_ID (C : in out Client) return Unsigned_32 is
      ID : constant Unsigned_32 := C.Next_Req_ID;
   begin
      C.Next_Req_ID := C.Next_Req_ID + 1;
      C.Active_Req_ID := ID;
      return ID;
   end Next_ID;

   procedure Send_Pkt
     (C   : in out Client;
      S   : in out SSH_Session.Session;
      Buf : in     Byte_Seq;
      Len : in     N32;
      OK  : out    Boolean)
   is
   begin
      OK := False;
      if C.Channel = SSH_Session.No_Channel or else Len = 0 then
         return;
      end if;
      SSH_Session.Send_Channel_Data
        (S, SSH_Session.Channel_Slot (C.Channel), Buf (Buf'First .. Buf'First + Len - 1), OK);
   end Send_Pkt;

   procedure Start
     (C       : in out Client;
      S       : in out SSH_Session.Session;
      Channel : in     SSH_Session.Channel_Slot)
   is
      Pkt : Byte_Seq (0 .. 63);
      Len : N32;
      OK  : Boolean;
   begin
      Initialize (C);
      C.Channel := Channel;
      SSH_SFTP.Build_Init (Pkt, Len);
      Send_Pkt (C, S, Pkt, Len, OK);
      if OK then
         C.State := Op_Wait_Version;
      end if;
   end Start;

   procedure Feed_Data
     (C    : in out Client;
      Data : in     Byte_Seq)
   is
   begin
      if C.RX = null then
         return;
      end if;
      for B of Data loop
         exit when C.RX_Len >= C.RX'Length;
         C.RX (C.RX_Len) := B;
         C.RX_Len := C.RX_Len + 1;
      end loop;
   end Feed_Data;

   procedure Sort_Entries (C : in out Client) is
      --  Simple insertion sort (<= 256 entries): directories first, then A-Z.
      function Less (A, B : Dir_Entry) return Boolean is
      begin
         if A.Is_Dir /= B.Is_Dir then
            return A.Is_Dir;
         end if;
         return A.Name (1 .. A.Name_Len) < B.Name (1 .. B.Name_Len);
      end Less;
   begin
      if C.Entries = null or else C.Entry_Count <= 1 then
         return;
      end if;
      for I in 2 .. C.Entry_Count loop
         declare
            Key : constant Dir_Entry := C.Entries (I);
            J   : Natural := I - 1;
         begin
            while J >= 1 and then Less (Key, C.Entries (J)) loop
               C.Entries (J + 1) := C.Entries (J);
               J := J - 1;
            end loop;
            C.Entries (J + 1) := Key;
         end;
      end loop;
   end Sort_Entries;

   procedure Request_List_Dir
     (C    : in out Client;
      S    : in out SSH_Session.Session;
      Path : in     String;
      OK   : out    Boolean)
   is
      Pkt : Byte_Seq (0 .. 2047);
      Len : N32;
      Req : Unsigned_32;
      N   : constant Natural := Natural'Min (Path'Length, SSH_SFTP.Max_Path_Bytes);
   begin
      OK := False;
      if not C.Ready or else C.State /= Op_Idle or else N = 0 then
         return;
      end if;
      C.Pending_Dir := [others => ' '];
      C.Pending_Dir (1 .. N) := Path (Path'First .. Path'First + N - 1);
      C.Pend_Dir_Len := N;
      C.Staging_Count := 0;
      Req := Next_ID (C);
      SSH_SFTP.Build_Path_Request
        (SSH_SFTP.FXP_OPENDIR, Req, C.Pending_Dir (1 .. N), Pkt, Len);
      Send_Pkt (C, S, Pkt, Len, OK);
      if OK then
         C.State := Op_Wait_Opendir;
      end if;
   end Request_List_Dir;

   procedure Request_Stat_Token
     (C        : in out Client;
      S        : in out SSH_Session.Session;
      Path     : in     String;
      Screen_X : in     Natural;
      Screen_Y : in     Natural;
      Line_No  : in     Natural;
      OK       : out    Boolean)
   is
      Pkt : Byte_Seq (0 .. 2047);
      Len : N32;
      Req : Unsigned_32;
      N   : constant Natural := Natural'Min (Path'Length, SSH_SFTP.Max_Path_Bytes);
   begin
      OK := False;
      if not C.Ready or else C.State /= Op_Idle or else N = 0 then
         return;
      end if;
      C.Stat_Path_Buf := [others => ' '];
      C.Stat_Path_Buf (1 .. N) := Path (Path'First .. Path'First + N - 1);
      C.Stat_Path_Len := N;
      C.Stat_X := Screen_X;
      C.Stat_Y := Screen_Y;
      C.Stat_Line := Line_No;
      Req := Next_ID (C);
      SSH_SFTP.Build_Path_Request
        (SSH_SFTP.FXP_STAT, Req, C.Stat_Path_Buf (1 .. N), Pkt, Len);
      Send_Pkt (C, S, Pkt, Len, OK);
      if OK then
         C.State := Op_Wait_Stat;
      end if;
   end Request_Stat_Token;

   procedure Request_Download
     (C        : in out Client;
      S        : in out SSH_Session.Session;
      Path     : in     String;
      For_Edit : in     Boolean;
      OK       : out    Boolean)
   is
      Pkt : Byte_Seq (0 .. 2047);
      Len : N32;
      Req : Unsigned_32;
      N   : constant Natural := Natural'Min (Path'Length, SSH_SFTP.Max_Path_Bytes);
   begin
      OK := False;
      if not C.Ready or else C.State /= Op_Idle or else N = 0 then
         return;
      end if;
      C.Xfer_Path := [others => ' '];
      C.Xfer_Path (1 .. N) := Path (Path'First .. Path'First + N - 1);
      C.Xfer_Path_Len := N;
      C.Xfer_For_Edit := For_Edit;
      C.Xfer_Len := 0;
      C.Xfer_Offset := 0;
      Req := Next_ID (C);
      SSH_SFTP.Build_Open (Req, C.Xfer_Path (1 .. N), SSH_SFTP.FXF_READ, Pkt, Len);
      Send_Pkt (C, S, Pkt, Len, OK);
      if OK then
         C.State := Op_Wait_DL_Open;
      end if;
   end Request_Download;

   procedure Request_Upload_Atomic
     (C    : in out Client;
      S    : in out SSH_Session.Session;
      Path : in     String;
      Data : in     Byte_Seq;
      OK   : out    Boolean)
   is
      Pkt : Byte_Seq (0 .. 2047);
      Len : N32;
      Req : Unsigned_32;
      N   : constant Natural := Natural'Min (Path'Length, SSH_SFTP.Max_Path_Bytes - 12);
   begin
      OK := False;
      if not C.Ready or else C.State /= Op_Idle or else N = 0
        or else C.Xfer_Buf = null or else Data'Length > Max_Transfer_Bytes
      then
         return;
      end if;
      C.Xfer_Path := [others => ' '];
      C.Xfer_Path (1 .. N) := Path (Path'First .. Path'First + N - 1);
      C.Xfer_Path_Len := N;
      for I in N32 range 0 .. Data'Length - 1 loop
         C.Xfer_Buf (I) := Data (Data'First + I);
      end loop;
      C.Xfer_Len := Data'Length;
      C.Xfer_Offset := 0;
      Req := Next_ID (C);
      SSH_SFTP.Build_Open
        (Req, C.Xfer_Path (1 .. N) & ".cussh-tmp",
         SSH_SFTP.FXF_WRITE or SSH_SFTP.FXF_CREAT or SSH_SFTP.FXF_TRUNC,
         Pkt, Len);
      Send_Pkt (C, S, Pkt, Len, OK);
      if OK then
         C.State := Op_Wait_UL_Open;
      end if;
   end Request_Upload_Atomic;

   procedure Set_Evt_Detail (Evt : in out SFTP_Event; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, Evt.Detail'Length);
   begin
      Evt.Detail := [others => ' '];
      Evt.Detail (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      Evt.Detail_Len := N;
   end Set_Evt_Detail;

   procedure Poll_Event
     (C   : in out Client;
      S   : in out SSH_Session.Session;
      Evt : out    SFTP_Event)
   is
      Pkt     : Byte_Seq (0 .. 18_431);
      Pkt_Len : N32;
      Send_OK : Boolean;
   begin
      Evt := (others => <>);
      if C.RX = null or else C.RX_Len < 4 then
         return;
      end if;

      declare
         HR   : Reader := (Pos => 0, Limit => C.RX_Len, Error => False);
         PLen : Unsigned_32;
         Need : N32;
      begin
         Get_U32 (C.RX.all, HR, PLen);
         if HR.Error or else PLen = 0 or else PLen > 128_000 then
            C.RX_Len := 0;
            return;
         end if;
         Need := 4 + N32 (PLen);
         if C.RX_Len < Need then
            return;
         end if;

         declare
            R     : Reader := (Pos => 4, Limit => Need, Error => False);
            PType : Byte;
            Val   : Unsigned_32;
         begin
            Get_Byte (C.RX.all, R, PType);
            Get_U32 (C.RX.all, R, Val);

            --  Ignore stale responses (e.g. FXP_STATUS from a prior fire-and-forget
            --  FXP_CLOSE) so they never corrupt the currently active request!
            if C.State not in Op_Idle | Op_Wait_Version and then Val /= C.Active_Req_ID then
               null;
            else
            case C.State is
               when Op_Idle =>
                  null;

               when Op_Wait_Version =>
                  if PType = SSH_SFTP.FXP_VERSION then
                     declare
                        Req : constant Unsigned_32 := Next_ID (C);
                     begin
                        SSH_SFTP.Build_Path_Request (SSH_SFTP.FXP_REALPATH, Req, ".", Pkt, Pkt_Len);
                        Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        C.State := (if Send_OK then Op_Wait_Realpath else Op_Idle);
                     end;
                  end if;

               when Op_Wait_Realpath =>
                  if PType = SSH_SFTP.FXP_NAME then
                     declare
                        Count    : Unsigned_32;
                        NF, NL   : N32;
                     begin
                        Get_U32 (C.RX.all, R, Count);
                        if not R.Error and then Count >= 1 then
                           Get_Slice (C.RX.all, R, NF, NL);
                           if not R.Error and then NL > 0 then
                              declare
                                 N : constant Natural := Natural'Min (Natural (NL), SSH_SFTP.Max_Path_Bytes);
                              begin
                                 C.Current_Dir := [others => ' '];
                                 for I in 0 .. N - 1 loop
                                    C.Current_Dir (1 + I) :=
                                      Character'Val (Natural (C.RX (NF + N32 (I))));
                                 end loop;
                                 C.Cur_Dir_Len := N;
                              end;
                           end if;
                        end if;
                        C.Ready := True;
                        C.State := Op_Idle;
                        Evt.Kind := SE_Ready;
                        Evt.Path (1 .. C.Cur_Dir_Len) := C.Current_Dir (1 .. C.Cur_Dir_Len);
                        Evt.Path_Len := C.Cur_Dir_Len;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     C.Ready := True;
                     C.Current_Dir (1) := '/';
                     C.Cur_Dir_Len := 1;
                     C.State := Op_Idle;
                     Evt.Kind := SE_Ready;
                  end if;

               when Op_Wait_Opendir =>
                  if PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                        Req    : Unsigned_32;
                     begin
                        Get_Slice (C.RX.all, R, HF, HL);
                        if not R.Error and then HL <= SSH_SFTP.Max_Handle_Bytes then
                           C.Dir_Handle.Len := HL;
                           for I in 0 .. HL - 1 loop
                              C.Dir_Handle.Bytes (I) := C.RX (HF + I);
                           end loop;
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Readdir (Req, C.Dir_Handle, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                           C.State := (if Send_OK then Op_Wait_Readdir else Op_Idle);
                        else
                           C.State := Op_Idle;
                        end if;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     C.State := Op_Idle;
                     Evt.Kind := SE_Error;
                     Set_Evt_Detail (Evt, "SFTP OPENDIR failed");
                  end if;

               when Op_Wait_Readdir =>
                  if PType = SSH_SFTP.FXP_NAME then
                     declare
                        Count        : Unsigned_32;
                        NF, NL       : N32;
                        LF, LL       : N32;
                        Attrs        : SSH_SFTP.File_Attrs;
                        Req          : Unsigned_32;
                     begin
                        Get_U32 (C.RX.all, R, Count);
                        for K in 1 .. Natural'Min (Natural (Count), 1024) loop
                           pragma Unreferenced (K);
                           Get_Slice (C.RX.all, R, NF, NL);
                           Get_Slice (C.RX.all, R, LF, LL);
                           SSH_SFTP.Parse_Attrs (C.RX.all, R, Attrs);
                           exit when R.Error;
                           if C.Staging_Entries /= null and then C.Staging_Count < Max_Entries and then NL > 0 then
                              declare
                                 N    : constant Natural := Natural'Min (Natural (NL), SSH_SFTP.Max_Name_Bytes);
                                 Name : String (1 .. N);
                              begin
                                 for I in 0 .. N - 1 loop
                                    Name (1 + I) := Character'Val (Natural (C.RX (NF + N32 (I))));
                                 end loop;
                                 if Name /= "." and then Name /= ".." then
                                    C.Staging_Count := C.Staging_Count + 1;
                                    declare
                                       E : Dir_Entry renames C.Staging_Entries (C.Staging_Count);
                                    begin
                                       E := (others => <>);
                                       E.Name (1 .. N) := Name;
                                       E.Name_Len := N;
                                       E.Is_Dir := SSH_SFTP.Is_Directory (Attrs);
                                       E.Is_Symlink := SSH_SFTP.Is_Symlink (Attrs);
                                       E.Size := Attrs.Size;
                                       E.Permissions := Attrs.Permissions;
                                       E.Mtime := Attrs.Mtime;
                                    end;
                                 end if;
                              end;
                           end if;
                        end loop;

                        if C.Staging_Count < Max_Entries then
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Readdir (Req, C.Dir_Handle, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        else
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Close (Req, C.Dir_Handle, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                           declare
                              Tmp : constant Dir_Array_Access := C.Entries;
                           begin
                              C.Entries := C.Staging_Entries;
                              C.Staging_Entries := Tmp;
                              C.Entry_Count := C.Staging_Count;
                           end;
                           C.Current_Dir := C.Pending_Dir;
                           C.Cur_Dir_Len := C.Pend_Dir_Len;
                           Sort_Entries (C);
                           C.State := Op_Idle;
                           Evt.Kind := SE_Dir_Listed;
                           Evt.Path (1 .. C.Cur_Dir_Len) := C.Current_Dir (1 .. C.Cur_Dir_Len);
                           Evt.Path_Len := C.Cur_Dir_Len;
                        end if;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     --  EOF (or end of directory listing): close handle and swap atomically!
                     declare
                        Req : constant Unsigned_32 := Next_ID (C);
                        Tmp : constant Dir_Array_Access := C.Entries;
                     begin
                        SSH_SFTP.Build_Close (Req, C.Dir_Handle, Pkt, Pkt_Len);
                        Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        C.Entries := C.Staging_Entries;
                        C.Staging_Entries := Tmp;
                        C.Entry_Count := C.Staging_Count;
                     end;
                     C.Current_Dir := C.Pending_Dir;
                     C.Cur_Dir_Len := C.Pend_Dir_Len;
                     Sort_Entries (C);
                     C.State := Op_Idle;
                     Evt.Kind := SE_Dir_Listed;
                     Evt.Path (1 .. C.Cur_Dir_Len) := C.Current_Dir (1 .. C.Cur_Dir_Len);
                     Evt.Path_Len := C.Cur_Dir_Len;
                  end if;

               when Op_Wait_Stat =>
                  Evt.Kind := SE_Token_Stat;
                  Evt.Path (1 .. C.Stat_Path_Len) := C.Stat_Path_Buf (1 .. C.Stat_Path_Len);
                  Evt.Path_Len := C.Stat_Path_Len;
                  Evt.Screen_X := C.Stat_X;
                  Evt.Screen_Y := C.Stat_Y;
                  Evt.Line_No := C.Stat_Line;
                  if PType = SSH_SFTP.FXP_ATTRS then
                     SSH_SFTP.Parse_Attrs (C.RX.all, R, Evt.Attrs);
                     Evt.Exists := not R.Error;
                  else
                     Evt.Exists := False;
                  end if;
                  C.State := Op_Idle;

               when Op_Wait_DL_Open =>
                  if PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                        Req    : Unsigned_32;
                     begin
                        Get_Slice (C.RX.all, R, HF, HL);
                        if not R.Error and then HL <= SSH_SFTP.Max_Handle_Bytes then
                           C.File_Handle.Len := HL;
                           for I in 0 .. HL - 1 loop
                              C.File_Handle.Bytes (I) := C.RX (HF + I);
                           end loop;
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Read (Req, C.File_Handle, 0, Read_Chunk_Bytes, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                           C.State := (if Send_OK then Op_Wait_DL_Read else Op_Idle);
                        else
                           C.State := Op_Idle;
                        end if;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     C.State := Op_Idle;
                     Evt.Kind := SE_Error;
                     Set_Evt_Detail (Evt, "SFTP OPEN for download failed");
                  end if;

               when Op_Wait_DL_Read =>
                  if PType = SSH_SFTP.FXP_DATA then
                     declare
                        DF, DL : N32;
                        Req    : Unsigned_32;
                     begin
                        Get_Slice (C.RX.all, R, DF, DL);
                        if not R.Error and then C.Xfer_Buf /= null then
                           for I in 0 .. DL - 1 loop
                              exit when C.Xfer_Len >= Max_Transfer_Bytes;
                              C.Xfer_Buf (C.Xfer_Len) := C.RX (DF + I);
                              C.Xfer_Len := C.Xfer_Len + 1;
                           end loop;
                        end if;
                        if DL > 0 and then C.Xfer_Len < Max_Transfer_Bytes then
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Read
                             (Req, C.File_Handle, Unsigned_64 (C.Xfer_Len), Read_Chunk_Bytes, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        else
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Close (Req, C.File_Handle, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                           C.State := Op_Idle;
                           Evt.Kind := SE_Download_Done;
                           Evt.Path (1 .. C.Xfer_Path_Len) := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                           Evt.Path_Len := C.Xfer_Path_Len;
                           Evt.For_Edit := C.Xfer_For_Edit;
                           Evt.Data_Len := C.Xfer_Len;
                        end if;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Req : constant Unsigned_32 := Next_ID (C);
                     begin
                        SSH_SFTP.Build_Close (Req, C.File_Handle, Pkt, Pkt_Len);
                        Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                     end;
                     C.State := Op_Idle;
                     Evt.Kind := SE_Download_Done;
                     Evt.Path (1 .. C.Xfer_Path_Len) := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                     Evt.Path_Len := C.Xfer_Path_Len;
                     Evt.For_Edit := C.Xfer_For_Edit;
                     Evt.Data_Len := C.Xfer_Len;
                  end if;

               when Op_Wait_UL_Open =>
                  if PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                        Req    : Unsigned_32;
                     begin
                        Get_Slice (C.RX.all, R, HF, HL);
                        if not R.Error and then HL <= SSH_SFTP.Max_Handle_Bytes then
                           C.File_Handle.Len := HL;
                           for I in 0 .. HL - 1 loop
                              C.File_Handle.Bytes (I) := C.RX (HF + I);
                           end loop;
                           if C.Xfer_Len > 0 and then C.Xfer_Buf /= null then
                              declare
                                 Chunk : constant N32 := N32'Min (Write_Chunk_Bytes, C.Xfer_Len);
                              begin
                                 Req := Next_ID (C);
                                 SSH_SFTP.Build_Write
                                   (Req, C.File_Handle, 0, C.Xfer_Buf (0 .. Chunk - 1), Pkt, Pkt_Len);
                                 Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                                 C.Xfer_Offset := Chunk;
                                 C.State := (if Send_OK then Op_Wait_UL_Write else Op_Idle);
                              end;
                           else
                              Req := Next_ID (C);
                              SSH_SFTP.Build_Close (Req, C.File_Handle, Pkt, Pkt_Len);
                              Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                              C.State := (if Send_OK then Op_Wait_UL_Close else Op_Idle);
                           end if;
                        else
                           C.State := Op_Idle;
                        end if;
                     end;
                  elsif PType = SSH_SFTP.FXP_STATUS then
                     C.State := Op_Idle;
                     Evt.Kind := SE_Error;
                     Set_Evt_Detail (Evt, "SFTP OPEN for upload failed");
                  end if;

               when Op_Wait_UL_Write =>
                  if PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Code : Unsigned_32;
                        Req  : Unsigned_32;
                     begin
                        Get_U32 (C.RX.all, R, Code);
                        if Code /= SSH_SFTP.FX_OK then
                           C.State := Op_Idle;
                           Evt.Kind := SE_Error;
                           Set_Evt_Detail (Evt, "SFTP WRITE failed");
                        elsif C.Xfer_Offset < C.Xfer_Len and then C.Xfer_Buf /= null then
                           declare
                              Rem_N : constant N32 := C.Xfer_Len - C.Xfer_Offset;
                              Chunk : constant N32 := N32'Min (Write_Chunk_Bytes, Rem_N);
                              Slice : Byte_Seq (0 .. Chunk - 1);
                           begin
                              for I in 0 .. Chunk - 1 loop
                                 Slice (I) := C.Xfer_Buf (C.Xfer_Offset + I);
                              end loop;
                              Req := Next_ID (C);
                              SSH_SFTP.Build_Write
                                (Req, C.File_Handle, Unsigned_64 (C.Xfer_Offset), Slice, Pkt, Pkt_Len);
                              Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                              C.Xfer_Offset := C.Xfer_Offset + Chunk;
                           end;
                        else
                           Req := Next_ID (C);
                           SSH_SFTP.Build_Close (Req, C.File_Handle, Pkt, Pkt_Len);
                           Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                           C.State := (if Send_OK then Op_Wait_UL_Close else Op_Idle);
                        end if;
                     end;
                  end if;

               when Op_Wait_UL_Close =>
                  if PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Req  : constant Unsigned_32 := Next_ID (C);
                        Dest : constant String := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                     begin
                        SSH_SFTP.Build_Posix_Rename (Req, Dest & ".cussh-tmp", Dest, Pkt, Pkt_Len);
                        Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        C.State := (if Send_OK then Op_Wait_UL_Rename else Op_Idle);
                     end;
                  end if;

               when Op_Wait_UL_Rename =>
                  if PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Code : Unsigned_32;
                     begin
                        Get_U32 (C.RX.all, R, Code);
                        if Code = SSH_SFTP.FX_OK then
                           C.State := Op_Idle;
                           Evt.Kind := SE_Upload_Done;
                           Evt.Path (1 .. C.Xfer_Path_Len) := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                           Evt.Path_Len := C.Xfer_Path_Len;
                           Evt.Data_Len := C.Xfer_Len;
                        else
                           --  Fallback for SFTP v3 servers without posix-rename@openssh.com:
                           --  remove existing target, then standard FXP_RENAME.
                           declare
                              Req  : constant Unsigned_32 := Next_ID (C);
                              Dest : constant String := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                           begin
                              SSH_SFTP.Build_Path_Request (SSH_SFTP.FXP_REMOVE, Req, Dest, Pkt, Pkt_Len);
                              Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                              C.State := (if Send_OK then Op_Wait_UL_Remove else Op_Idle);
                           end;
                        end if;
                     end;
                  end if;

               when Op_Wait_UL_Remove =>
                  if PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Req  : constant Unsigned_32 := Next_ID (C);
                        Dest : constant String := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                     begin
                        SSH_SFTP.Build_Rename (Req, Dest & ".cussh-tmp", Dest, Pkt, Pkt_Len);
                        Send_Pkt (C, S, Pkt, Pkt_Len, Send_OK);
                        C.State := (if Send_OK then Op_Wait_UL_Fallback_Rename else Op_Idle);
                     end;
                  end if;

               when Op_Wait_UL_Fallback_Rename =>
                  if PType = SSH_SFTP.FXP_STATUS then
                     declare
                        Code : Unsigned_32;
                     begin
                        Get_U32 (C.RX.all, R, Code);
                        C.State := Op_Idle;
                        if Code = SSH_SFTP.FX_OK then
                           Evt.Kind := SE_Upload_Done;
                           Evt.Path (1 .. C.Xfer_Path_Len) := C.Xfer_Path (1 .. C.Xfer_Path_Len);
                           Evt.Path_Len := C.Xfer_Path_Len;
                           Evt.Data_Len := C.Xfer_Len;
                        else
                           Evt.Kind := SE_Error;
                           Set_Evt_Detail (Evt, "SFTP RENAME failed during remote save");
                        end if;
                     end;
                  end if;
            end case;
            end if;
         end;

         --  Shift remaining SFTP stream bytes down
         declare
            Rem_N : constant N32 := C.RX_Len - Need;
         begin
            for I in 0 .. Rem_N - 1 loop
               C.RX (I) := C.RX (Need + I);
            end loop;
            C.RX_Len := Rem_N;
         end;
      end;
   end Poll_Event;

   procedure Resolve_Path
     (Base    : in  String;
      Rel     : in  String;
      Out_Buf : out String;
      Out_Len : out Natural)
   is
      procedure Put (S : String) is
         N : constant Natural := Natural'Min (S'Length, Out_Buf'Length);
      begin
         Out_Buf := [others => ' '];
         Out_Buf (Out_Buf'First .. Out_Buf'First + N - 1) := S (S'First .. S'First + N - 1);
         Out_Len := N;
      end Put;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      if Rel'Length = 0 then
         Put (Base);
         return;
      end if;
      if Rel (Rel'First) = '/' then
         Put (Rel);
         return;
      end if;
      if Rel = ".." then
         if Base'Length <= 1 then
            Put ("/");
            return;
         end if;
         declare
            Last_Idx : Natural := Base'Last;
         begin
            if Base (Last_Idx) = '/' and then Last_Idx > Base'First then
               Last_Idx := Last_Idx - 1;
            end if;
            while Last_Idx > Base'First and then Base (Last_Idx) /= '/' loop
               Last_Idx := Last_Idx - 1;
            end loop;
            if Last_Idx = Base'First then
               Put ("/");
            else
               Put (Base (Base'First .. Last_Idx - 1));
            end if;
         end;
         return;
      end if;
      if Base'Length = 0 or else Base = "/" then
         Put ("/" & Rel);
      elsif Base (Base'Last) = '/' then
         Put (Base & Rel);
      else
         Put (Base & "/" & Rel);
      end if;
   end Resolve_Path;

end CuSSH_SFTP_Client;
