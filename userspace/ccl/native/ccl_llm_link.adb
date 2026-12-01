with CuBit.Messages;
with CuBit.Llm_Protocol;
with CCL_Native_Bindings;

package body CCL_Llm_Link is
   use Interfaces;
   use type System.Address;
   use type CCL_Llm.Text_Access;
   package P renames CuBit.Llm_Protocol;

   Page_Bytes : constant := 4_096;
   Call_Deadline_MS : constant := 5_000;
   --  The first content allocation; it doubles from here as pieces arrive.
   First_Content_Bytes : constant := 16_384;

   --  Shared memory windows backed by CAP_MEMORY.
   type Window_Record is record
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Bytes : Natural := 0;
      Content : CCL_Llm.Text_Access := null;
      Content_Length : Natural := 0;
      Lost : Boolean := False;
   end record;
   Windows : array (Slot_Index) of Window_Record;
   States : array (Slot_Index) of Slot_State;

   function Window_Address (Slot : Slot_Index) return System.Address is
     (Windows (Slot).Loan.Base);
   function Window_Size (Slot : Slot_Index) return Natural is (Windows (Slot).Bytes);
   function Window_Buffer (Slot : Slot_Index) return CuBit.Memory_Loans.Buffer is
     (Windows (Slot).Loan);
   function State (Slot : Slot_Index) return Slot_State is (States (Slot));
   procedure Set_State (Slot : Slot_Index; Item : Slot_State) is
   begin
      States (Slot) := Item;
   end Set_State;

   procedure Open_Window (Slot : Slot_Index; Bytes : Positive; Opened : out Boolean) is
      Pages : constant Unsigned_64 := Unsigned_64 ((Bytes + Page_Bytes - 1) / Page_Bytes);
   begin
      Close_Window (Slot);
      CuBit.Memory_Loans.Create_Mapped (Pages, Windows (Slot).Loan, Opened);
      Windows (Slot).Bytes := (if Opened then Natural (Pages) * Page_Bytes else 0);
   end Open_Window;

   procedure Close_Window (Slot : Slot_Index) is
      W : Window_Record renames Windows (Slot);
   begin
      if CuBit.Memory_Loans.Ready (W.Loan) then
         declare
            Area : String (1 .. W.Bytes) with Import, Address => W.Loan.Base;
         begin
            Area := [others => Character'Val (0)];
         end;
         CuBit.Memory_Loans.Close (W.Loan);
      end if;
      CCL_Llm.Free (W.Content);
      W := (others => <>);
   end Close_Window;

   procedure Take_Content (Slot : Slot_Index; Content : out CCL_Llm.Text_Access; Length : out Natural) is
   begin
      Content := Windows (Slot).Content;
      Length := Windows (Slot).Content_Length;
      Windows (Slot).Content := null;
      Windows (Slot).Content_Length := 0;
   end Take_Content;

   function Content_Lost (Slot : Slot_Index) return Boolean is (Windows (Slot).Lost);

   --  Append the window's first Count bytes to Slot's content, growing it
   --  (doubling) up to the ceiling; past it the content is lost, and said so.
   procedure Append_Content (Slot : Slot_Index; Count : Natural) is
      W : Window_Record renames Windows (Slot);
      Piece : String (1 .. Count) with Import, Address => Window_Address (Slot);
   begin
      if W.Lost then
         return;
      elsif W.Content_Length + Count > CCL_Llm.MAXIMUM_CONTENT then
         W.Lost := True;
         CCL_Llm.Free (W.Content);
         W.Content_Length := 0;
         return;
      end if;
      if W.Content = null or else W.Content_Length + Count > W.Content'Length then
         declare
            Capacity : Natural := (if W.Content = null then First_Content_Bytes else W.Content'Length);
            Grown : CCL_Llm.Text_Access;
         begin
            while Capacity < W.Content_Length + Count loop
               Capacity := Natural'Min (2 * Capacity, CCL_Llm.MAXIMUM_CONTENT);
            end loop;
            Grown := new String (1 .. Capacity);
            if W.Content /= null then
               Grown (1 .. W.Content_Length) := W.Content (1 .. W.Content_Length);
               CCL_Llm.Free (W.Content);
            end if;
            W.Content := Grown;
         end;
      end if;
      W.Content (W.Content_Length + 1 .. W.Content_Length + Count) := Piece;
      W.Content_Length := W.Content_Length + Count;
   end Append_Content;

   procedure Poll_Slot (Slot : Slot_Index; Progress : in out Boolean) is
      S : Slot_State renames States (Slot);
      Size : constant Unsigned_64 := Unsigned_64 (Windows (Slot).Bytes);
      M : CuBit.Messages.Message;
      Tag : CuBit.Messages.MessageTag;
   begin
      while S.Used and then S.Text_Ready = 0 and then not S.Done loop
         M := CuBit.Messages.NULL_MESSAGE;
         M.tag := (label => P.Pull_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
         M.words := [S.Exchange, Size, 1, 0];
         Tag := CuBit.Messages.capCall
           (CCL_Native_Bindings.Llm, M, CuBit.Messages.Deadline_After (Call_Deadline_MS));
         if Tag.label = P.Reply_Text then
            if M.words (0) in 1 .. Size then
               S.Text_Ready := Natural (M.words (0));
               Progress := True;
            end if;
            exit;
         elsif Tag.label = P.Reply_Content and then M.words (0) in 1 .. Size then
            Append_Content (Slot, Natural (M.words (0)));
            Progress := True;
         elsif Tag.label = P.Reply_Done then
            S.Done := True;
            Progress := True;
            exit;
         else
            declare
               Area : array (0 .. Windows (Slot).Bytes - 1) of Unsigned_8
                 with Import, Address => Window_Address (Slot);
            begin
               Area := [others => 0];
               Area (P.Summary_Stop_Offset) := Unsigned_8 (P.Stop_Reason'Enum_Rep (P.Disconnected));
            end;
            S.Done := True;
            Progress := True;
            exit;
         end if;
      end loop;
   end Poll_Slot;

   procedure Pull (Slot : Slot_Index) is
      Ignore : Boolean := False;
   begin
      Poll_Slot (Slot, Ignore);
   end Pull;

   procedure Poll_All (Progress : out Boolean) is
   begin
      Progress := False;
      for Slot in Slot_Index loop
         Poll_Slot (Slot, Progress);
      end loop;
   end Poll_All;
end CCL_Llm_Link;
