pragma Ada_2022;
with Ada.Exceptions;
with Ada.Unchecked_Deallocation;
with Desktop_Endpoints;
with System; use System;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with Compositor_Requests;
with Desktop_Timing_Policy;

package body Desktop_Launch_Refresh is
   package AW renames Desktop_Async_Worker;
   package CR renames Compositor_Requests;

   Flight           : CR.State;
   Loan             : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Buffer_Address   : System.Address := System.Null_Address;
   Attempted        : Boolean := False;
   Initialized      : Boolean := False;
   Refresh_Wanted   : Boolean := False;
   Staged_Ready     : Boolean := False;
   Staged_Candidate : Desktop_Launch.Menu;

   --  Worker-owned incremental Lane 2 state (accessed only on Desktop_Async_Worker)
   type Worker_Phase is (Phase_Idle, Phase_Listing, Phase_Reading);
   Phase        : Worker_Phase := Phase_Idle;
   Local_Menu   : Desktop_Launch.Menu;
   Named_Count  : Natural := 0;
   Read_Index   : Positive := 1;

   type Key_Text is record
      Text   : String (1 .. 64) := [others => ' '];
      Length : Natural range 0 .. 64 := 0;
   end record;
   type Key_Text_Array is array (Positive range <>) of Key_Text;
   type Key_Text_Array_Access is access Key_Text_Array;
   procedure Free_Keys is new Ada.Unchecked_Deallocation
     (Key_Text_Array, Key_Text_Array_Access);
   Names : Key_Text_Array_Access := null;

   procedure Ensure_Names_Room (Needed : Positive) is
      Next_Cap : Positive;
      Grown    : Key_Text_Array_Access;
   begin
      if Names = null then
         Next_Cap := Positive'Max (16, Needed);
         Names := new Key_Text_Array (1 .. Next_Cap);
      elsif Needed > Names'Last then
         Next_Cap := Names'Length;
         while Next_Cap < Needed loop
            Next_Cap := Next_Cap * 2;
         end loop;
         Grown := new Key_Text_Array (1 .. Next_Cap);
         Grown (1 .. Names'Last) := Names.all;
         Free_Keys (Names);
         Names := Grown;
      end if;
   end Ensure_Names_Room;

   procedure Quarantine_Locked is
   begin
      CR.Quarantine (Flight);
      AW.Set_Ready_Locked (AW.Job_Launch_Refresh, False);
      debugPrint ("desktop: menu refresh uncertain; buffer retained" & ASCII.LF);
   end Quarantine_Locked;

   procedure Quarantine is
   begin
      AW.Lock;
      Quarantine_Locked;
      AW.Unlock;
   end Quarantine;

   procedure Call_Config
     (Local_Loan     : CuBit.Memory_Loans.Buffer;
      Label          : Unsigned_32;
      Key_Len        : Unsigned_64;
      Is_Listing     : Boolean;
      Out_Word0      : out Unsigned_64;
      Success        : out Boolean;
      Returned_Error : out Boolean)
   is
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Envelope : Boolean;
   begin
      Out_Word0 := 0;
      Msg.tag.label := Label;
      Msg.tag.length := 4;
      Msg.words := [0, 0, Key_Len, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Desktop_Endpoints.Config_Service, Msg, Local_Loan, Writable => True,
         Deadline => Deadline_After (2_000));
      Envelope := Tag /= NULL_TAG and then
        Tag.length = 1 and then Tag.protocol = 0 and then Tag.reserved = 0 and then
        Msg.words (1) = 0 and then Msg.words (2) = 0 and then Msg.words (3) = 0;
      Success := Envelope and then Tag.label = 16#F000# and then
        (if Is_Listing then Msg.words (0) <= 256 else Msg.words (0) <= 4096);
      Returned_Error := Envelope and then Msg.words (0) = 0 and then
        (Tag.label in 16#F007# | 16#F060# or else
         (Is_Listing and then Tag.label = 16#F061#));
      if Success then
         Out_Word0 := Msg.words (0);
      end if;
   end Call_Config;

   procedure Step_Launch_Refresh (More_Work : out Boolean; Notify_Main : out Boolean) is
      Prefix         : constant String := "desktop.launch.";
      Local_Loan     : CuBit.Memory_Loans.Buffer;
      Local_Buf_Addr : System.Address;
      Is_Ready_Init  : Boolean;
      Start_New      : Boolean := False;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      Is_Ready_Init := Initialized and then not CR.Faulted (Flight);
      if Is_Ready_Init and then Phase = Phase_Idle then
         if Refresh_Wanted then
            Refresh_Wanted := False;
            Start_New := True;
         else
            AW.Unlock;
            return;
         end if;
      end if;
      Local_Loan := Loan;
      Local_Buf_Addr := Buffer_Address;
      AW.Unlock;

      if not Is_Ready_Init then
         Desktop_Launch.Clear (Local_Menu);
         Phase := Phase_Idle;
         return;
      end if;

      if Start_New then
         Desktop_Launch.Clear (Local_Menu);
         Named_Count := 0;
         Read_Index := 1;
         Phase := Phase_Listing;
      end if;

      begin
         if Phase = Phase_Listing then
            declare
               Buffer  : String (1 .. 4096) with Import, Address => Local_Buf_Addr;
               W0      : Unsigned_64;
               OK, Err : Boolean;
            begin
               Buffer := [others => ASCII.NUL];
               Buffer (1 .. Prefix'Length) := Prefix;
               Call_Config (Local_Loan, 16#0603#, Prefix'Length, True, W0, OK, Err);
               if not (OK or else Err) then
                  Desktop_Launch.Clear (Local_Menu);
                  Phase := Phase_Idle;
                  AW.Lock;
                  Quarantine_Locked;
                  AW.Unlock;
                  return;
               end if;
               if OK then
                  declare
                     Pos   : Positive := 1;
                     Valid : Boolean := True;
                  begin
                     for I in 1 .. Natural (W0) loop
                        declare
                           First : constant Positive := Pos;
                        begin
                           while Pos <= Buffer'Last and then Buffer (Pos) /= ASCII.NUL loop
                              Pos := Pos + 1;
                           end loop;
                           if Pos > Buffer'Last or else Pos = First then
                              Valid := False;
                              exit;
                           end if;
                           if Pos - First in 1 .. 64 then
                              Named_Count := Named_Count + 1;
                              Ensure_Names_Room (Named_Count);
                              Names (Named_Count).Text (1 .. Pos - First) := Buffer (First .. Pos - 1);
                              Names (Named_Count).Length := Pos - First;
                           end if;
                           Pos := Pos + 1;
                        end;
                     end loop;
                     if not Valid then
                        Named_Count := 0;
                     end if;
                  end;
                  for I in 2 .. Named_Count loop
                     declare
                        Item : constant Key_Text := Names (I);
                        J    : Natural := I - 1;
                     begin
                        while J >= 1 and then Names (J).Text (1 .. Names (J).Length) >
                          Item.Text (1 .. Item.Length)
                        loop
                           Names (J + 1) := Names (J);
                           J := J - 1;
                        end loop;
                        Names (J + 1) := Item;
                     end;
                  end loop;
               end if;
               if Named_Count > 0 then
                  Read_Index := 1;
                  Phase := Phase_Reading;
                  More_Work := True;
               else
                  Phase := Phase_Idle;
                  AW.Lock;
                  Desktop_Launch.Clear (Staged_Candidate);
                  Staged_Ready := True;
                  AW.Set_Ready_Locked (AW.Job_Launch_Refresh, True);
                  More_Work := Refresh_Wanted;
                  AW.Unlock;
                  Notify_Main := True;
               end if;
            end;
         elsif Phase = Phase_Reading then
            declare
               Buffer  : String (1 .. 4096) with Import, Address => Local_Buf_Addr;
               K       : Key_Text renames Names (Read_Index);
               W0      : Unsigned_64;
               OK, Err : Boolean;
            begin
               Buffer := [others => ASCII.NUL];
               Buffer (1 .. K.Length) := K.Text (1 .. K.Length);
               Call_Config (Local_Loan, 16#0600#, Unsigned_64 (K.Length), False, W0, OK, Err);
               if not (OK or else Err) then
                  Desktop_Launch.Clear (Local_Menu);
                  Phase := Phase_Idle;
                  AW.Lock;
                  Quarantine_Locked;
                  AW.Unlock;
                  return;
               end if;
               if OK and then W0 in 1 .. 512 then
                  declare
                     Source : String (1 .. Natural (W0)) with Import, Address => Local_Buf_Addr;
                     Item   : Desktop_Launch.Entry_Info;
                     Dec_OK : Boolean;
                  begin
                     Desktop_Launch.Decode (Source, Item, Dec_OK);
                     if Dec_OK then
                        Desktop_Launch.Append (Local_Menu, Item);
                     end if;
                  end;
               end if;
               if Read_Index < Named_Count then
                  Read_Index := Read_Index + 1;
                  More_Work := True;
               else
                  declare
                     Count_Val : constant Natural := Local_Menu.Count;
                  begin
                     Phase := Phase_Idle;
                     AW.Lock;
                     Desktop_Launch.Replace (Staged_Candidate, Local_Menu);
                     Staged_Ready := True;
                     AW.Set_Ready_Locked (AW.Job_Launch_Refresh, True);
                     More_Work := Refresh_Wanted;
                     AW.Unlock;
                     if Desktop_Timing_Policy.Enabled then
                        debugPrint ("desktop: menu refresh ready count=" & Count_Val'Image & ASCII.LF);
                     end if;
                     Notify_Main := True;
                  end;
               end if;
            end;
         end if;
      exception
         when E : others =>
            Desktop_Launch.Clear (Local_Menu);
            Phase := Phase_Idle;
            begin
               declare
                  Msg : constant String :=
                    "desktop: launch refresh step exception: " &
                    Ada.Exceptions.Exception_Information (E);
               begin
                  debugPrint (Msg & ASCII.LF);
               end;
            exception
               when others =>
                  null;
            end;
      end;
   end Step_Launch_Refresh;

   procedure Initialize is
      New_Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      OK       : Boolean := False;
   begin
      AW.Start;
      AW.Lock;
      if Attempted then
         AW.Unlock;
         return;
      end if;
      Attempted := True;
      AW.Register_Handler_Locked (AW.Job_Launch_Refresh, Step_Launch_Refresh'Access);
      AW.Unlock;

      CuBit.Memory_Loans.Create_Mapped (2, New_Loan, OK);
      AW.Lock;
      if not OK then
         Quarantine_Locked;
         AW.Unlock;
         return;
      end if;
      Loan := New_Loan;
      Buffer_Address := New_Loan.Base;
      Initialized := True;
      AW.Unlock;
   end Initialize;

   procedure Request is
   begin
      Initialize;
      AW.Lock;
      Refresh_Wanted := True;
      AW.Set_Pending_Locked (AW.Job_Launch_Refresh, True);
      AW.Unlock;
   end Request;

   procedure Pump (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
   begin
      Initialize;
   end Pump;

   function Can_Take (Visible : Boolean) return Boolean is
      Result : Boolean;
   begin
      if Visible then
         return False;
      end if;
      AW.Lock;
      Result := not CR.Faulted (Flight) and then Staged_Ready;
      AW.Unlock;
      return Result;
   end Can_Take;

   function Has_Ready return Boolean is (Can_Take (False));

   procedure Take (Visible : Boolean; Items : out Desktop_Launch.Menu; Updated : out Boolean) is
      Published_Count : Natural := 0;
   begin
      Items := (Entries => null, Count => 0);
      Updated := False;
      AW.Lock;
      if not Visible and then not CR.Faulted (Flight) and then Staged_Ready then
         Staged_Ready := False;
         AW.Set_Ready_Locked (AW.Job_Launch_Refresh, False);
         if Staged_Candidate.Count > 0 then
            Desktop_Launch.Replace (Items, Staged_Candidate);
            Updated := True;
            Published_Count := Items.Count;
         else
            Desktop_Launch.Clear (Staged_Candidate);
         end if;
      end if;
      AW.Unlock;
      if Updated and then Desktop_Timing_Policy.Enabled then
         debugPrint ("desktop: menu refresh published count=" & Published_Count'Image & ASCII.LF);
      end if;
   end Take;

   procedure Stop is
   begin
      AW.Lock;
      Refresh_Wanted := False;
      Staged_Ready := False;
      AW.Set_Pending_Locked (AW.Job_Launch_Refresh, False);
      AW.Set_Ready_Locked (AW.Job_Launch_Refresh, False);
      Desktop_Launch.Clear (Staged_Candidate);
      AW.Unlock;
   end Stop;
end Desktop_Launch_Refresh;
