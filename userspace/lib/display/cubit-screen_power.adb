------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Screen_Power with SPARK_Mode is

   procedure Enter_Active
     (S      : in out State;
      Reason : Wake_Reason;
      Now_Ms : Monotonic_Millis)
     with Post => Invariant (S) and then S.Phase = Phase_Active
   is
   begin
      S.Phase                  := Phase_Active;
      S.Last_Input_Ms          := Now_Ms;
      S.Phase_Entered_Ms       := Now_Ms;
      S.Grace_Until_Ms         := 0;
      S.Wake_Attempts          := 0;
      S.Next_Wake_Retry_Ms     := 0;
      S.Last_Wake              := Reason;
      S.Preview_Active         := False;
      S.Hardware_Blanked       := False;
      S.Software_Blank_Painted := False;
   end Enter_Active;

   procedure Enter_Blanked
     (S      : in out State;
      Now_Ms : Monotonic_Millis;
      Grace  : Monotonic_Millis)
     with Post => Invariant (S) and then S.Phase = Phase_Blanked
   is
   begin
      S.Phase                  := Phase_Blanked;
      S.Phase_Entered_Ms       := Now_Ms;
      S.Grace_Until_Ms         := (if Grace > 0 then Saturating_Add (Now_Ms, Grace) else 0);
      S.Wake_Attempts          := 0;
      S.Next_Wake_Retry_Ms     := 0;
      S.Preview_Active         := False;
      S.Hardware_Blanked       := False;
      S.Software_Blank_Painted := False;
      if S.Blank_Cycles < Unsigned_64'Last then
         S.Blank_Cycles := S.Blank_Cycles + 1;
      end if;
   end Enter_Blanked;

   procedure Begin_Wake
     (S       : in out State;
      Reason  : Wake_Reason;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S)
   is
   begin
      if S.Hardware_Blanked then
         S.Phase                  := Phase_Waking;
         S.Last_Input_Ms          := Now_Ms;
         S.Phase_Entered_Ms       := Now_Ms;
         S.Grace_Until_Ms         := 0;
         S.Preview_Active         := False;
         S.Software_Blank_Painted := False;
         S.Last_Wake              := Reason;
         S.Wake_Attempts          := 1;
         S.Next_Wake_Retry_Ms     := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
         Command                  := Cmd_Power_On;
      else
         Enter_Active (S, Reason, Now_Ms);
         Command := Cmd_None;
      end if;
   end Begin_Wake;

   function Reason_For (Kind : Input_Event_Kind) return Wake_Reason is
     (case Kind is
        when Input_Key_Press | Input_Key_Release => Wake_Keyboard,
        when Input_Pointer_Button                => Wake_Pointer_Button,
        when Input_Pointer_Motion                => Wake_Pointer_Motion,
        when Input_Pointer_Wheel                 => Wake_Pointer_Wheel);

   function Elapsed_Since (Origin, Now_Ms : Monotonic_Millis) return Monotonic_Millis is
     (if Now_Ms >= Origin then Now_Ms - Origin else 0);

   procedure Init
     (S      : out State;
      Now_Ms : Monotonic_Millis)
   is
   begin
      S :=
        (Phase                  => Phase_Active,
         Last_Input_Ms          => Now_Ms,
         Phase_Entered_Ms       => Now_Ms,
         Grace_Until_Ms         => 0,
         Inhibit_Count          => 0,
         Wake_Attempts          => 0,
         Next_Wake_Retry_Ms     => 0,
         Last_Wake              => Wake_None,
         Preview_Active         => False,
         Hardware_Blanked       => False,
         Software_Blank_Painted => False,
         Last_Trigger_Seq       => 0,
         Blank_Cycles           => 0,
         Wake_Retrains          => 0);
   end Init;

   procedure Add_Inhibit (S : in out State) is
   begin
      if S.Inhibit_Count < Inhibit_Depth'Last then
         S.Inhibit_Count := S.Inhibit_Count + 1;
      end if;
   end Add_Inhibit;

   procedure Release_Inhibit (S : in out State) is
   begin
      if S.Inhibit_Count > 0 then
         S.Inhibit_Count := S.Inhibit_Count - 1;
      end if;
   end Release_Inhibit;

   procedure Observe_Input
     (S       : in out State;
      Cfg     : Policy;
      Kind    : Input_Event_Kind;
      Delta_P : Pointer_Delta_Pixels;
      Now_Ms  : Monotonic_Millis;
      Swallow : out Boolean;
      Command : out Output_Power_Command)
   is
      Significant_Motion : constant Boolean :=
        Kind /= Input_Pointer_Motion or else Delta_P >= Cfg.Motion_Threshold;
      In_Grace : constant Boolean :=
        S.Grace_Until_Ms /= 0 and then Now_Ms < S.Grace_Until_Ms;
   begin
      Swallow := False;
      Command := Cmd_None;

      case S.Phase is
         when Phase_Active =>
            if Significant_Motion then
               S.Last_Input_Ms := Now_Ms;
            end if;

         when Phase_Screensaver =>
            if Kind = Input_Key_Release then
               Swallow := True;
            elsif Kind = Input_Pointer_Motion and then (not Significant_Motion or else In_Grace) then
               Swallow := False;
            elsif In_Grace and then Kind = Input_Pointer_Button then
               Swallow := True;
            else
               Enter_Active (S, Reason_For (Kind), Now_Ms);
               Swallow := Kind in Input_Key_Press | Input_Pointer_Button | Input_Pointer_Wheel;
            end if;

         when Phase_Blanked =>
            if Kind = Input_Key_Release then
               Swallow := True;
            elsif Kind = Input_Pointer_Motion and then (not Significant_Motion or else In_Grace) then
               Swallow := True;
            elsif In_Grace and then Kind = Input_Pointer_Button then
               Swallow := True;
            else
               Swallow := True;
               Begin_Wake (S, Reason_For (Kind), Now_Ms, Command);
            end if;

         when Phase_Waking =>
            if Significant_Motion then
               S.Last_Input_Ms := Now_Ms;
            end if;
            Swallow := Kind in Input_Key_Press | Input_Key_Release |
                               Input_Pointer_Button | Input_Pointer_Wheel;
      end case;
   end Observe_Input;

   procedure Tick
     (S       : in out State;
      Cfg     : Policy;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
   is
      Elapsed : constant Monotonic_Millis := Elapsed_Since (S.Last_Input_Ms, Now_Ms);
      Has_Blank : constant Boolean := Cfg.Blank_Delay /= Never;
      Has_Saver : constant Boolean := Cfg.Saver /= Saver_Off and then Cfg.Saver_Delay /= Never;
   begin
      Command := Cmd_None;

      case S.Phase is
         when Phase_Active =>
            if S.Inhibit_Count > 0 then
               return;
            end if;
            if Has_Blank and then Elapsed >= To_Millis (Cfg.Blank_Delay) then
               Enter_Blanked (S, Now_Ms, Grace => 0);
               Command := Cmd_Power_Off;
            elsif Has_Saver and then Elapsed >= To_Millis (Cfg.Saver_Delay) then
               S.Phase                  := Phase_Screensaver;
               S.Phase_Entered_Ms       := Now_Ms;
               S.Grace_Until_Ms         := 0;
               S.Preview_Active         := False;
               S.Hardware_Blanked       := False;
               S.Software_Blank_Painted := False;
            end if;

         when Phase_Screensaver =>
            if S.Preview_Active then
               return;
            end if;
            if S.Inhibit_Count > 0 then
               Enter_Active (S, Wake_Policy_Disabled, Now_Ms);
            elsif Has_Blank and then Elapsed >= To_Millis (Cfg.Blank_Delay) then
               Enter_Blanked (S, Now_Ms, Grace => 0);
               Command := Cmd_Power_Off;
            end if;

         when Phase_Blanked =>
            null;

         when Phase_Waking =>
            if S.Next_Wake_Retry_Ms /= 0 and then Now_Ms >= S.Next_Wake_Retry_Ms then
               if S.Wake_Attempts < Max_Wake_Retries then
                  S.Wake_Attempts      := S.Wake_Attempts + 1;
                  S.Next_Wake_Retry_Ms := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
                  if Cfg.Retrain_On_KVM_Wake then
                     if S.Wake_Retrains < Unsigned_64'Last then
                        S.Wake_Retrains := S.Wake_Retrains + 1;
                     end if;
                     Command := Cmd_Power_Retrain;
                  else
                     Command := Cmd_Power_On;
                  end if;
               else
                  --  Bounded KVM fallback: stop blocking input if monitor
                  --  remains physically switched away on a KVM. When HPD
                  --  returns later, Display_Scenes + GPU driver relight it.
                  Enter_Active (S, S.Last_Wake, Now_Ms);
               end if;
            end if;
      end case;
   end Tick;

   procedure Record_Power_Result
     (S                    : in out State;
      Cfg                  : Policy;
      Applied              : Output_Power_Command;
      All_Succeeded        : Boolean;
      Any_Hardware_Blanked : Boolean;
      Now_Ms               : Monotonic_Millis;
      Follow_Up            : out Output_Power_Command)
   is
   begin
      Follow_Up := Cmd_None;

      case Applied is
         when Cmd_None =>
            null;

         when Cmd_Power_Off =>
            if S.Phase = Phase_Blanked then
               S.Hardware_Blanked := Any_Hardware_Blanked;
            end if;

         when Cmd_Power_On | Cmd_Power_Retrain =>
            if All_Succeeded then
               Enter_Active (S, S.Last_Wake, Now_Ms);
            elsif S.Phase = Phase_Waking then
               if Applied = Cmd_Power_On and then Cfg.Retrain_On_KVM_Wake
                 and then S.Wake_Attempts < Max_Wake_Retries
               then
                  S.Wake_Attempts      := S.Wake_Attempts + 1;
                  S.Next_Wake_Retry_Ms := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
                  if S.Wake_Retrains < Unsigned_64'Last then
                     S.Wake_Retrains := S.Wake_Retrains + 1;
                  end if;
                  Follow_Up := Cmd_Power_Retrain;
               elsif S.Wake_Attempts >= Max_Wake_Retries then
                  Enter_Active (S, S.Last_Wake, Now_Ms);
               else
                  S.Next_Wake_Retry_Ms := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
               end if;
            end if;
      end case;
   end Record_Power_Result;

   procedure Note_Software_Blank_Painted (S : in out State) is
   begin
      if S.Phase = Phase_Blanked then
         S.Software_Blank_Painted := True;
      end if;
   end Note_Software_Blank_Painted;

   procedure Apply_Policy_Change
     (S       : in out State;
      Cfg     : Policy;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
   is
   begin
      Command := Cmd_None;
      if S.Phase = Phase_Screensaver and then not S.Preview_Active
        and then (Cfg.Saver = Saver_Off or else Cfg.Saver_Delay = Never)
      then
         Enter_Active (S, Wake_Policy_Disabled, Now_Ms);
      elsif S.Phase = Phase_Blanked and then Cfg.Blank_Delay = Never then
         Begin_Wake (S, Wake_Policy_Disabled, Now_Ms, Command);
      end if;
   end Apply_Policy_Change;

   procedure Apply_Trigger
     (S       : in out State;
      Cfg     : Policy;
      Req     : Trigger_Request;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
   is
      pragma Unreferenced (Cfg);
   begin
      Command := Cmd_None;
      if Req.Sequence = 0 or else Req.Sequence = S.Last_Trigger_Seq then
         return;
      end if;
      S.Last_Trigger_Seq := Req.Sequence;

      case Req.Kind is
         when Trigger_None =>
            null;

         when Trigger_Preview =>
            S.Phase                  := Phase_Screensaver;
            S.Phase_Entered_Ms       := Now_Ms;
            S.Grace_Until_Ms         := Saturating_Add (Now_Ms, Trigger_Grace_Ms);
            S.Wake_Attempts          := 0;
            S.Next_Wake_Retry_Ms     := 0;
            S.Preview_Active         := True;
            S.Hardware_Blanked       := False;
            S.Software_Blank_Painted := False;

         when Trigger_Blank_Now =>
            Enter_Blanked (S, Now_Ms, Grace => Trigger_Grace_Ms);
            Command := Cmd_Power_Off;

         when Trigger_Retrain_Now =>
            S.Phase                  := Phase_Waking;
            S.Last_Input_Ms          := Now_Ms;
            S.Phase_Entered_Ms       := Now_Ms;
            S.Grace_Until_Ms         := 0;
            S.Preview_Active         := False;
            S.Software_Blank_Painted := False;
            S.Last_Wake              := Wake_External_Trigger;
            S.Wake_Attempts          := 1;
            S.Next_Wake_Retry_Ms     := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
            if S.Wake_Retrains < Unsigned_64'Last then
               S.Wake_Retrains := S.Wake_Retrains + 1;
            end if;
            Command := Cmd_Power_Retrain;

         when Trigger_Wake =>
            if S.Phase = Phase_Blanked then
               Begin_Wake (S, Wake_External_Trigger, Now_Ms, Command);
            elsif S.Phase = Phase_Screensaver then
               Enter_Active (S, Wake_External_Trigger, Now_Ms);
            end if;
      end case;
   end Apply_Trigger;

   procedure Note_Output_Reconnected
     (S       : in out State;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
   is
   begin
      Command := Cmd_None;
      if S.Phase = Phase_Waking then
         S.Last_Wake          := Wake_Output_Hotplug;
         S.Next_Wake_Retry_Ms := Saturating_Add (Now_Ms, Wake_Retry_Interval_Ms);
         if S.Wake_Retrains < Unsigned_64'Last then
            S.Wake_Retrains := S.Wake_Retrains + 1;
         end if;
         Command := Cmd_Power_Retrain;
      end if;
   end Note_Output_Reconnected;

   function Next_Deadline_Ms
     (S      : State;
      Cfg    : Policy;
      Now_Ms : Monotonic_Millis) return Monotonic_Millis
   is
      Result    : Monotonic_Millis := No_Deadline;
      Has_Blank : constant Boolean := Cfg.Blank_Delay /= Never;
      Has_Saver : constant Boolean := Cfg.Saver /= Saver_Off and then Cfg.Saver_Delay /= Never;
      Cand      : Monotonic_Millis;
   begin
      case S.Phase is
         when Phase_Active =>
            if S.Inhibit_Count > 0 then
               return No_Deadline;
            end if;
            if Has_Saver then
               Cand := Saturating_Add (S.Last_Input_Ms, To_Millis (Cfg.Saver_Delay));
               if Cand < Result then
                  Result := Cand;
               end if;
            end if;
            if Has_Blank then
               Cand := Saturating_Add (S.Last_Input_Ms, To_Millis (Cfg.Blank_Delay));
               if Cand < Result then
                  Result := Cand;
               end if;
            end if;
            if Result /= No_Deadline and then Result < Now_Ms then
               return Now_Ms;
            end if;
            return Result;

         when Phase_Screensaver =>
            if S.Preview_Active or else S.Inhibit_Count > 0 or else not Has_Blank then
               return No_Deadline;
            end if;
            Cand := Saturating_Add (S.Last_Input_Ms, To_Millis (Cfg.Blank_Delay));
            return (if Cand < Now_Ms then Now_Ms else Cand);

         when Phase_Blanked =>
            return No_Deadline;

         when Phase_Waking =>
            if S.Next_Wake_Retry_Ms = 0 then
               return Now_Ms;
            elsif S.Next_Wake_Retry_Ms < Now_Ms then
               return Now_Ms;
            else
               return S.Next_Wake_Retry_Ms;
            end if;
      end case;
   end Next_Deadline_Ms;

   ---------------------------------------------------------------------------
   --  Canonical ASCII config.svc codecs
   ---------------------------------------------------------------------------
   function Saver_Tag (Kind : Screensaver_Kind) return String is
     (case Kind is
        when Saver_Off       => "off",
        when Saver_Blank     => "blank",
        when Saver_Clock     => "clock",
        when Saver_Starfield => "starfield",
        when Saver_Emblem    => "emblem");

   function Saver_Label (Kind : Screensaver_Kind) return String is
     (case Kind is
        when Saver_Off       => "Off",
        when Saver_Blank     => "Blank Screen",
        when Saver_Clock     => "Floating Clock",
        when Saver_Starfield => "Starfield",
        when Saver_Emblem    => "CuBit Emblem");

   function Trigger_Tag (Kind : Trigger_Kind) return String is
     (case Kind is
        when Trigger_None        => "none",
        when Trigger_Preview     => "preview",
        when Trigger_Blank_Now   => "blank",
        when Trigger_Retrain_Now => "retrain",
        when Trigger_Wake        => "wake");

   procedure Append_Text
     (Buffer : in out Encoded_Buffer;
      Last   : in out Natural;
      Text   : String)
     with Pre  => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
   begin
      for I in Text'Range loop
         pragma Loop_Invariant (Last <= Max_Encoded_Length);
         if Last < Max_Encoded_Length then
            Last := Last + 1;
            Buffer (Last) := Text (I);
         end if;
      end loop;
   end Append_Text;

   procedure Append_Unsigned
     (Buffer : in out Encoded_Buffer;
      Last   : in out Natural;
      Value  : Unsigned_32)
     with Pre  => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
      Digits_Buf : String (1 .. 10) := [others => '0'];
      First      : Positive := 10;
      Rem_Val    : Unsigned_32 := Value;
   begin
      if Rem_Val = 0 then
         Append_Text (Buffer, Last, "0");
         return;
      end if;
      while Rem_Val > 0 loop
         pragma Loop_Invariant (First in 1 .. 10);
         Digits_Buf (First) := Character'Val (Character'Pos ('0') + Natural (Rem_Val mod 10));
         Rem_Val := Rem_Val / 10;
         exit when Rem_Val = 0 or else First = 1;
         First := First - 1;
      end loop;
      Append_Text (Buffer, Last, Digits_Buf (First .. 10));
   end Append_Unsigned;

   procedure Encode_Policy
     (Item   : Policy;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
   is
   begin
      Buffer := [others => ' '];
      Last   := 0;
      Append_Text (Buffer, Last, "v1 saver=");
      Append_Text (Buffer, Last, Saver_Tag (Item.Saver));
      Append_Text (Buffer, Last, " saver_s=");
      Append_Unsigned (Buffer, Last, Unsigned_32 (Item.Saver_Delay));
      Append_Text (Buffer, Last, " blank_s=");
      Append_Unsigned (Buffer, Last, Unsigned_32 (Item.Blank_Delay));
      Append_Text (Buffer, Last, " kvm_retrain=");
      Append_Text (Buffer, Last, (if Item.Retrain_On_KVM_Wake then "1" else "0"));
      if Last = 0 then
         Last := 1;
      end if;
   end Encode_Policy;

   procedure Parse_Unsigned_32
     (Text  : String;
      Value : out Unsigned_32;
      OK    : out Boolean)
   is
      Acc : Unsigned_64 := 0;
   begin
      Value := 0;
      OK    := False;
      if Text'Length = 0 or else Text'Length > 10 then
         return;
      end if;
      for I in Text'Range loop
         pragma Loop_Invariant (Acc <= Unsigned_64 (Unsigned_32'Last));
         if Text (I) not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (Text (I)) - Character'Pos ('0'));
         if Acc > Unsigned_64 (Unsigned_32'Last) then
            return;
         end if;
      end loop;
      Value := Unsigned_32 (Acc);
      OK    := True;
   end Parse_Unsigned_32;

   function Equal_Text (Left, Right : String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for Offset in 0 .. Left'Length - 1 loop
         if Left (Left'First + Offset) /= Right (Right'First + Offset) then
            return False;
         end if;
      end loop;
      return True;
   end Equal_Text;

   procedure Next_Token
     (Source : String;
      Cursor : in out Positive;
      First  : out Positive;
      Last   : out Natural;
      Found  : out Boolean)
     with Pre  => Source'Length > 0 and then Cursor in Source'First .. Source'Last,
          Post => Cursor in Source'First .. Source'Last and then
                  (if Found then
                      First in Source'First .. Source'Last and then
                      Last in First .. Source'Last)
   is
      Pos : Positive := Cursor;
   begin
      First := Source'First;
      Last  := 0;
      Found := False;
      while Pos <= Source'Last and then (Source (Pos) = ' ' or else Source (Pos) = ASCII.HT) loop
         pragma Loop_Invariant (Pos in Source'First .. Source'Last);
         if Pos = Source'Last then
            Cursor := Source'Last;
            return;
         end if;
         Pos := Pos + 1;
      end loop;
      if Source (Pos) = ' ' or else Source (Pos) = ASCII.HT then
         Cursor := Source'Last;
         return;
      end if;
      First := Pos;
      while Pos < Source'Last and then Source (Pos + 1) /= ' ' and then Source (Pos + 1) /= ASCII.HT loop
         pragma Loop_Invariant (Pos in First .. Source'Last);
         Pos := Pos + 1;
      end loop;
      Last  := Pos;
      Found := True;
      if Pos < Source'Last then
         Cursor := Pos + 1;
      else
         Cursor := Source'Last;
      end if;
   end Next_Token;

   procedure Decode_Policy
     (Source : String;
      Item   : out Policy;
      Valid  : out Boolean)
   is
      Pos         : Positive;
      T_First     : Positive;
      T_Last      : Natural;
      Found       : Boolean;
      Has_Saver   : Boolean := False;
      Has_Saver_S : Boolean := False;
      Has_Blank_S : Boolean := False;
      Has_KVM     : Boolean := False;
      Done        : Boolean := False;
   begin
      Item  := Default_Policy;
      Valid := False;
      if Source'Length = 0 or else Source'Length > Max_Encoded_Length then
         return;
      end if;
      Pos := Source'First;
      Next_Token (Source, Pos, T_First, T_Last, Found);
      if not Found or else not Equal_Text (Source (T_First .. T_Last), "v1") then
         return;
      end if;
      if T_Last = Source'Last then
         return;
      end if;

      while not Done loop
         pragma Loop_Invariant (Pos in Source'First .. Source'Last);
         Next_Token (Source, Pos, T_First, T_Last, Found);
         exit when not Found;

         declare
            Tok : constant String := Source (T_First .. T_Last);
            Eq  : Natural := 0;
         begin
            for I in Tok'Range loop
               pragma Loop_Invariant (Eq = 0);
               if Tok (I) = '=' then
                  Eq := I;
                  exit;
               end if;
            end loop;
            if Eq = 0 or else Eq = Tok'First or else Eq = Tok'Last then
               return;
            end if;
            declare
               K   : constant String := Tok (Tok'First .. Eq - 1);
               V   : constant String := Tok (Eq + 1 .. Tok'Last);
               Num : Unsigned_32;
               OK  : Boolean;
            begin
               if Equal_Text (K, "saver") then
                  if Equal_Text (V, "off") then
                     Item.Saver := Saver_Off;
                  elsif Equal_Text (V, "blank") then
                     Item.Saver := Saver_Blank;
                  elsif Equal_Text (V, "clock") then
                     Item.Saver := Saver_Clock;
                  elsif Equal_Text (V, "starfield") then
                     Item.Saver := Saver_Starfield;
                  elsif Equal_Text (V, "emblem") then
                     Item.Saver := Saver_Emblem;
                  else
                     return;
                  end if;
                  Has_Saver := True;
               elsif Equal_Text (K, "saver_s") then
                  Parse_Unsigned_32 (V, Num, OK);
                  if not OK or else Num > Unsigned_32 (Timeout_Seconds'Last) then
                     return;
                  end if;
                  Item.Saver_Delay := Timeout_Seconds (Num);
                  Has_Saver_S := True;
               elsif Equal_Text (K, "blank_s") then
                  Parse_Unsigned_32 (V, Num, OK);
                  if not OK or else Num > Unsigned_32 (Timeout_Seconds'Last) then
                     return;
                  end if;
                  Item.Blank_Delay := Timeout_Seconds (Num);
                  Has_Blank_S := True;
               elsif Equal_Text (K, "kvm_retrain") then
                  if Equal_Text (V, "1") then
                     Item.Retrain_On_KVM_Wake := True;
                  elsif Equal_Text (V, "0") then
                     Item.Retrain_On_KVM_Wake := False;
                  else
                     return;
                  end if;
                  Has_KVM := True;
               else
                  return;
               end if;
            end;
         end;

         if T_Last = Source'Last then
            Done := True;
         end if;
      end loop;

      Valid := Has_Saver and then Has_Saver_S and then Has_Blank_S and then Has_KVM;
   end Decode_Policy;

   procedure Encode_Trigger
     (Item   : Trigger_Request;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
   is
   begin
      Buffer := [others => ' '];
      Last   := 0;
      Append_Text (Buffer, Last, "v1 ");
      Append_Unsigned (Buffer, Last, Unsigned_32 (Item.Sequence));
      Append_Text (Buffer, Last, " ");
      Append_Text (Buffer, Last, Trigger_Tag (Item.Kind));
      if Last = 0 then
         Last := 1;
      end if;
   end Encode_Trigger;

   procedure Decode_Trigger
     (Source : String;
      Item   : out Trigger_Request;
      Valid  : out Boolean)
   is
      Pos     : Positive;
      T_First : Positive;
      T_Last  : Natural;
      Found   : Boolean;
      Seq_Val : Unsigned_32;
      Seq_OK  : Boolean;
   begin
      Item  := (Sequence => 0, Kind => Trigger_None);
      Valid := False;
      if Source'Length = 0 or else Source'Length > Max_Encoded_Length then
         return;
      end if;
      Pos := Source'First;

      Next_Token (Source, Pos, T_First, T_Last, Found);
      if not Found or else not Equal_Text (Source (T_First .. T_Last), "v1")
        or else T_Last = Source'Last
      then
         return;
      end if;

      Next_Token (Source, Pos, T_First, T_Last, Found);
      if not Found or else T_Last = Source'Last then
         return;
      end if;
      Parse_Unsigned_32 (Source (T_First .. T_Last), Seq_Val, Seq_OK);
      if not Seq_OK then
         return;
      end if;

      Next_Token (Source, Pos, T_First, T_Last, Found);
      if not Found then
         return;
      end if;
      declare
         Tag : constant String := Source (T_First .. T_Last);
      begin
         if Equal_Text (Tag, "none") then
            Item.Kind := Trigger_None;
         elsif Equal_Text (Tag, "preview") then
            Item.Kind := Trigger_Preview;
         elsif Equal_Text (Tag, "blank") then
            Item.Kind := Trigger_Blank_Now;
         elsif Equal_Text (Tag, "retrain") then
            Item.Kind := Trigger_Retrain_Now;
         elsif Equal_Text (Tag, "wake") then
            Item.Kind := Trigger_Wake;
         else
            return;
         end if;
      end;

      if T_Last < Source'Last then
         for I in T_Last + 1 .. Source'Last loop
            if Source (I) /= ' ' and then Source (I) /= ASCII.HT then
               return;
            end if;
         end loop;
      end if;

      Item.Sequence := Trigger_Sequence (Seq_Val);
      Valid := True;
   end Decode_Trigger;
end CuBit.Screen_Power;
