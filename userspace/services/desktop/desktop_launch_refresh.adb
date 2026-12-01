with Desktop_Endpoints;
with System; use System;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with Compositor_Requests;
with Compositor_Refresh;
with Desktop_Timing_Policy;

package body Desktop_Launch_Refresh is
   package CR renames Compositor_Requests;
   package RF is new Compositor_Refresh (Desktop_Launch.Maximum_Entries);
   use type RF.Phase;
   Schedule : RF.State;
   Flight : CR.State;
   Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Buffer_Address : System.Address := System.Null_Address;
   Attempted, Initialized : Boolean := False;
   Candidate : Desktop_Launch.Menu;
   type Key_Text is record
      Text : String (1 .. 64) := [others => ' '];
      Length : Natural range 0 .. 64 := 0;
   end record;
   Names : array (1 .. Desktop_Launch.Maximum_Entries) of Key_Text;

   procedure Quarantine is
   begin
      CR.Quarantine (Flight);
      debugPrint ("desktop: menu refresh uncertain; buffer retained" & ASCII.LF);
   end Quarantine;

   procedure Initialize is
      OK : Boolean;
   begin
      if Attempted then return; end if;
      Attempted := True;
      CuBit.Memory_Loans.Create_Mapped (2, Loan, OK);
      if not OK then Quarantine; return; end if;
      Buffer_Address := Loan.Base;
      Initialized := True;
   end Initialize;

   procedure Request is
   begin RF.Request (Schedule); end Request;

   procedure Pump (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Prefix : constant String := "desktop.launch.";
      Envelope, Success, Returned_Error : Boolean;
   begin
      if not Initialized or else not CR.Available (Flight) then return; end if;
      if RF.Current (Schedule) = RF.Idle and then RF.Requested (Schedule) then
         Candidate := (others => <>);
         RF.Start (Schedule);
      end if;
      if RF.Current (Schedule) not in RF.Listing | RF.Reading then return; end if;
      declare
         Buffer : String (1 .. 4096) with Import, Address => Buffer_Address;
      begin
         Buffer := [others => ASCII.NUL];
         if RF.Current (Schedule) = RF.Listing then
            Buffer (1 .. Prefix'Length) := Prefix;
            Msg.tag.label := 16#0603#;
            Msg.words (2) := Prefix'Length;
         else
            declare K : Key_Text renames Names (RF.Index (Schedule));
            begin
               Buffer (1 .. K.Length) := K.Text (1 .. K.Length);
               Msg.tag.label := 16#0600#;
               Msg.words (2) := Unsigned_64 (K.Length);
            end;
         end if;
      end;
      Msg.tag.length := 4;
      Msg.words (0) := 0;
      Msg.words (1) := 0;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Desktop_Endpoints.Config_Service, Msg, Loan, Writable => True,
         Deadline => Deadline_After (2_000));
      Envelope := Tag /= NULL_TAG and then
        Tag.length = 1 and then Tag.protocol = 0 and then Tag.reserved = 0 and then
        Msg.words (1) = 0 and then Msg.words (2) = 0 and then Msg.words (3) = 0;
      Success := Envelope and then Tag.label = 16#F000# and then
        (if RF.Current (Schedule) = RF.Listing then Msg.words (0) <= 256
         else RF.Current (Schedule) = RF.Reading and then Msg.words (0) <= 4096);
      Returned_Error := Envelope and then Msg.words (0) = 0 and then
        (Tag.label in 16#F007# | 16#F060# or else
         (RF.Current (Schedule) = RF.Listing and then Tag.label = 16#F061#));
      if not (Success or Returned_Error) then
         Quarantine;
         return;
      end if;
      if RF.Current (Schedule) = RF.Listing then
         declare
            Buffer : String (1 .. 4096) with Import, Address => Buffer_Address;
            Pos : Positive := 1;
            Named : RF.Item_Count := 0;
            Valid : Boolean := True;
         begin
            if Success then
               for I in 1 .. Natural (Msg.words (0)) loop
                  declare First : constant Positive := Pos;
                  begin
                     while Pos <= Buffer'Last and then Buffer (Pos) /= ASCII.NUL loop
                        Pos := Pos + 1;
                     end loop;
                     if Pos > Buffer'Last or else Pos = First then Valid := False; exit; end if;
                     if Named < Names'Last and then Pos - First in 1 .. 64 then
                        Named := Named + 1;
                        Names (Named).Text (1 .. Pos - First) := Buffer (First .. Pos - 1);
                        Names (Named).Length := Pos - First;
                     end if;
                     Pos := Pos + 1;
                  end;
               end loop;
            end if;
            if not Valid then Named := 0; end if;
            for I in 2 .. Named loop
               declare Item : constant Key_Text := Names (I); J : Natural := I - 1;
               begin
                  while J >= 1 and then Names (J).Text (1 .. Names (J).Length) >
                    Item.Text (1 .. Item.Length)
                  loop Names (J + 1) := Names (J); J := J - 1; end loop;
                  Names (J + 1) := Item;
               end;
            end loop;
            RF.Listed (Schedule, Named);
         end;
      elsif RF.Current (Schedule) = RF.Reading then
         if Success and then Msg.words (0) in 1 .. 512 then
            declare
               Source : String (1 .. Natural (Msg.words (0))) with Import, Address => Buffer_Address;
               Item : Desktop_Launch.Entry_Info;
               OK : Boolean;
            begin
               Desktop_Launch.Decode (Source, Item, OK);
               if OK then Desktop_Launch.Append (Candidate, Item); end if;
            end;
         end if;
         RF.Read_Item (Schedule);
      end if;
      if RF.Current (Schedule) = RF.Ready and then Desktop_Timing_Policy.Enabled then
         debugPrint ("desktop: menu refresh ready count=" & Candidate.Count'Image & ASCII.LF);
      end if;
   end Pump;

   function Can_Take (Visible : Boolean) return Boolean is
     (not Visible and then not CR.Faulted (Flight) and then RF.Current (Schedule) = RF.Ready);

   procedure Take (Visible : Boolean; Items : out Desktop_Launch.Menu; Updated : out Boolean) is
      Published : Boolean;
   begin
      Items := (others => <>);
      Updated := False;
      if CR.Faulted (Flight) then return; end if;
      RF.Publish (Schedule, Visible, Published);
      if Published and then Candidate.Count > 0 then
         Items := Candidate;
         Updated := True;
         if Desktop_Timing_Policy.Enabled then
            debugPrint ("desktop: menu refresh published count=" & Candidate.Count'Image & ASCII.LF);
         end if;
      end if;
   end Take;
end Desktop_Launch_Refresh;
