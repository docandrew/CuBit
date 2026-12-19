------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for screenshot.app (APP-010.5).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Screenshot_CCL is
   package SM renames Screenshot_Model;

   --  Reusable static QOI export buffer (keeps stack usage minimal).
   Max_QOI_Bytes : constant Positive := 2_097_152;
   QOI_Scratch   : SM.Byte_Array (1 .. Max_QOI_Bytes) := [others => 0];

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Append (Buf : in out String; Len : in out Natural; S : String) is
   begin
      for Ch of S loop
         exit when Len >= Buf'Last;
         Len := Len + 1;
         Buf (Len) := Ch;
      end loop;
   end Append;

   procedure Set_Reply
     (Result  : out RPC_Result;
      OK      : Boolean;
      Changed : Boolean;
      Text    : String)
   is
      L : Natural := 0;
   begin
      Result.OK := OK;
      Result.Changed := Changed;
      Result.Body_Text := [others => ' '];
      Append (Result.Body_Text, L, Text);
      Result.Body_Len := L;
   end Set_Reply;

   function Parse_Nat (S : String; Default : Natural := 0) return Natural is
      V : Natural := 0;
      Have : Boolean := False;
   begin
      for Ch of S loop
         if Ch in '0' .. '9' then
            Have := True;
            if V < 1_000_000 then
               V := V * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
            end if;
         elsif Have then
            exit;
         end if;
      end loop;
      return (if Have then V else Default);
   end Parse_Nat;

   procedure Next_Field
     (S     : String;
      Pos   : in out Positive;
      First : out Positive;
      Last  : out Natural)
   is
      P : Positive := Pos;
   begin
      if P > S'Last then
         First := S'First;
         Last := 0;
         return;
      end if;
      First := P;
      while P <= S'Last and then S (P) /= '|' loop
         P := P + 1;
      end loop;
      Last := P - 1;
      Pos := (if P <= S'Last then P + 1 else S'Last + 1);
   end Next_Field;

   function Parse_Mode (S : String) return SM.Capture_Mode is
   begin
      if S = "window" or else S = "Window" then
         return SM.Mode_Window;
      elsif S = "full" or else S = "Full" or else S = "fullscreen" then
         return SM.Mode_Full_Screen;
      else
         return SM.Mode_Region;
      end if;
   end Parse_Mode;

   function Parse_Ink (S : String) return SM.Ink_Color is
   begin
      if S = "amber" or else S = "Amber" or else S = "yellow" then
         return SM.Ink_Amber;
      elsif S = "cobalt" or else S = "blue" or else S = "Blue" then
         return SM.Ink_Cobalt;
      elsif S = "emerald" or else S = "green" or else S = "Green" then
         return SM.Ink_Emerald;
      elsif S = "black" or else S = "Black" then
         return SM.Ink_Black;
      else
         return SM.Ink_Red;
      end if;
   end Parse_Ink;

   procedure Dispatch
     (M      : in out Screenshot_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
   begin
      if Op = "screenshot.capture" then
         declare
            Mode : constant SM.Capture_Mode := Parse_Mode (Arg);
         begin
            SM.Capture_Demo (M, Mode, With_Demo_Annotations => False);
            Set_Reply
              (Result, True, True,
               "CAPTURED|" & SM.Mode_Label (Mode) & "|"
               & Trim_Nat (M.Img_W) & "x" & Trim_Nat (M.Img_H));
         end;

      elsif Op = "screenshot.crop" then
         if Arg = "apply" then
            declare
               Applied : Boolean := False;
            begin
               SM.Apply_Crop (M, Applied);
               if Applied then
                  Set_Reply
                    (Result, True, True,
                     "CROPPED|" & Trim_Nat (M.Img_W) & "x" & Trim_Nat (M.Img_H));
               else
                  Set_Reply (Result, False, False, "ERR|no active crop");
               end if;
            end;
         else
            declare
               Pos : Positive := (if Arg'Length > 0 then Arg'First else 1);
               F1, F2, F3, F4 : Positive;
               L1, L2, L3, L4 : Natural;
            begin
               Next_Field (Arg, Pos, F1, L1);
               Next_Field (Arg, Pos, F2, L2);
               Next_Field (Arg, Pos, F3, L3);
               Next_Field (Arg, Pos, F4, L4);
               if L4 >= F4 then
                  SM.Set_Crop
                    (M,
                     (X => Parse_Nat (Arg (F1 .. L1)),
                      Y => Parse_Nat (Arg (F2 .. L2)),
                      W => Parse_Nat (Arg (F3 .. L3)),
                      H => Parse_Nat (Arg (F4 .. L4))));
                  Set_Reply
                    (Result, True, True,
                     "CROP_SET|" & Trim_Nat (M.Crop.W) & "x" & Trim_Nat (M.Crop.H));
               else
                  Set_Reply (Result, False, False, "ERR|expected x|y|w|h or apply");
               end if;
            end;
         end if;

      elsif Op = "screenshot.annotate" then
         declare
            Pos : Positive := (if Arg'Length > 0 then Arg'First else 1);
            F1, F2, F3, F4, F5, F6 : Positive;
            L1, L2, L3, L4, L5, L6 : Natural;
            Kind : SM.Annotation_Kind := SM.Ann_Arrow;
            Ink  : SM.Ink_Color := M.Ink;
         begin
            Next_Field (Arg, Pos, F1, L1);
            Next_Field (Arg, Pos, F2, L2);
            Next_Field (Arg, Pos, F3, L3);
            Next_Field (Arg, Pos, F4, L4);
            Next_Field (Arg, Pos, F5, L5);
            Next_Field (Arg, Pos, F6, L6);
            if L5 < F5 then
               Set_Reply (Result, False, False, "ERR|expected kind|x0|y0|x1|y1[|color]");
               return;
            end if;
            declare
               KS : constant String := Arg (F1 .. L1);
            begin
               if KS = "box" then
                  Kind := SM.Ann_Box;
               elsif KS = "highlight" then
                  Kind := SM.Ann_Highlight;
               elsif KS = "redact" then
                  Kind := SM.Ann_Redact;
               else
                  Kind := SM.Ann_Arrow;
               end if;
            end;
            if L6 >= F6 then
               Ink := Parse_Ink (Arg (F6 .. L6));
            end if;
            SM.Add_Annotation
              (M, Kind, Ink,
               Parse_Nat (Arg (F2 .. L2)),
               Parse_Nat (Arg (F3 .. L3)),
               Parse_Nat (Arg (F4 .. L4)),
               Parse_Nat (Arg (F5 .. L5)));
            Set_Reply (Result, True, True, "ANNOTATED|" & Trim_Nat (M.Ann_Count));
         end;

      elsif Op = "screenshot.remove-bg" then
         if Arg = "restore" then
            SM.Restore_Background (M);
            Set_Reply (Result, True, True, "BG_RESTORED|0%");
         elsif Arg = "" or else Arg = "auto" then
            declare
               Pct : Natural := 0;
            begin
               SM.Auto_Remove_Background (M, Pct);
               Set_Reply (Result, True, True, "BG_REMOVED|" & Trim_Nat (Pct) & "%");
            end;
         else
            declare
               Pos : Positive := Arg'First;
               F1, F2 : Positive;
               L1, L2 : Natural;
               Pct : Natural := 0;
            begin
               Next_Field (Arg, Pos, F1, L1);
               Next_Field (Arg, Pos, F2, L2);
               if L2 >= F2 then
                  SM.Magic_Wand_Remove_At
                    (M, Parse_Nat (Arg (F1 .. L1)), Parse_Nat (Arg (F2 .. L2)), Pct);
                  Set_Reply (Result, True, True, "BG_WAND|" & Trim_Nat (Pct) & "%");
               else
                  Set_Reply (Result, False, False, "ERR|expected auto, restore, or x|y");
               end if;
            end;
         end if;

      elsif Op = "screenshot.undo" then
         declare
            Undone : Boolean := False;
         begin
            SM.Undo_Annotation (M, Undone);
            Set_Reply
              (Result, Undone, Undone,
               (if Undone then "UNDONE|" & Trim_Nat (M.Ann_Count) else "ERR|nothing to undo"));
         end;

      elsif Op = "screenshot.save" then
         declare
            Len : Natural := 0;
            OK  : Boolean := False;
         begin
            SM.Encode_QOI (M, QOI_Scratch, Len, OK);
            if OK then
               Set_Reply
                 (Result, True, False,
                  "SAVED|QOI|" & Trim_Nat (M.Img_W) & "x" & Trim_Nat (M.Img_H)
                  & "|" & Trim_Nat (Len) & "B");
            else
               Set_Reply (Result, False, False, "ERR|encode failed");
            end if;
         end;

      elsif Op = "screenshot.list" then
         declare
            Buf : String (1 .. Max_Response_Len) := [others => ' '];
            L   : Natural := 0;
         begin
            for I in 1 .. M.History_Count loop
               declare
                  H : SM.History_Entry renames M.History (I);
               begin
                  if H.Active then
                     if L > 0 then
                        Append (Buf, L, "" & ASCII.LF);
                     end if;
                     Append (Buf, L, Trim_Nat (H.Id) & "|");
                     Append (Buf, L, H.Time_Str (1 .. H.Time_Len) & "|");
                     Append (Buf, L, SM.Mode_Label (H.Mode) & "|");
                     Append (Buf, L, Trim_Nat (H.Width) & "x" & Trim_Nat (H.Height));
                  end if;
               end;
            end loop;
            Result.OK := True;
            Result.Changed := False;
            Result.Body_Text := Buf;
            Result.Body_Len := L;
         end;

      else
         Set_Reply (Result, False, False, "ERR|unknown op");
      end if;
   end Dispatch;

   procedure Format_Latest_Outlet
     (M      : Screenshot_Model.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
      L : Natural := 0;
   begin
      Buffer := [others => ' '];
      Append (Buffer, L, "SCREENSHOT|");
      Append (Buffer, L, Trim_Nat (M.Revision) & "|");
      Append (Buffer, L, SM.Mode_Label (M.Mode) & "|");
      Append (Buffer, L, Trim_Nat (M.Img_W) & "x" & Trim_Nat (M.Img_H) & "|");
      Append (Buffer, L, "ann=" & Trim_Nat (M.Ann_Count) & "|");
      Append (Buffer, L, "alpha_pct=" & Trim_Nat (M.Transparent_Pct));
      Length := L;
   end Format_Latest_Outlet;
end Screenshot_CCL;
