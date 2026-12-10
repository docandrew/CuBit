------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces;
with Type_Codecs;

package body Result_Bindings is
   use Ada.Strings.Unbounded;
   use type Interfaces.Unsigned_8;

   LF : constant Character := ASCII.LF;
   Hex : constant String := "0123456789ABCDEF";
   Readers : constant String := Type_Codecs.Readers;
   Writers : constant String := Type_Codecs.Writers;
   Header : constant String := "--  Generated with the ELF manifest; do not edit." & LF;

   procedure Write (Path, Text : String) is
      Output : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (Output, Ada.Text_IO.Out_File, Path);
      Ada.Text_IO.Put (Output, Text);
      Ada.Text_IO.Close (Output);
   end Write;

   function Byte_Image (Item : Interfaces.Unsigned_8) return String is
     ("16#" & Hex (Natural (Item / 16) + 1) & Hex (Natural (Item mod 16) + 1) & "#");

   function Digest_Text (Digest : CuBit.Result_Signatures.Identity) return String is
      Result : Unbounded_String;
   begin
      for B of Digest loop
         Append (Result, Hex (Natural (B / 16) + 1) & Hex (Natural (B mod 16) + 1));
      end loop;
      return To_String (Result);
   end Digest_Text;

   function Digest_Aggregate (Digest : CuBit.Result_Signatures.Identity) return String is
      Per_Line : constant := 8;
      Result : Unbounded_String := To_Unbounded_String ("     [");
   begin
      for I in Digest'Range loop
         Append (Result, Byte_Image (Digest (I)));
         if I = Digest'Last then
            Append (Result, "];");
         elsif I mod Per_Line = 0 then
            Append (Result, "," & LF & "      ");
         else
            Append (Result, ", ");
         end if;
      end loop;
      return To_String (Result);
   end Digest_Aggregate;

   function Signature_Comment (Signature : String) return String is
      Marker : constant String := " (type ";
      Indent : constant String := "--    ";
      Continued : constant String := "--      ";
      Line_Limit : constant := 100;
      Result : Unbounded_String := To_Unbounded_String (Indent);
      Column : Natural := Indent'Length;
   begin
      for I in Signature'Range loop
         if Signature'Last - I + 1 >= Marker'Length and then Signature (I .. I + Marker'Length - 1) = Marker then
            Append (Result, LF & Indent);
            Column := Indent'Length;
         elsif Signature (I) = ' ' and then Column >= Line_Limit then
            Append (Result, LF & Continued);
            Column := Continued'Length;
         else
            Append (Result, Signature (I));
            Column := Column + 1;
         end if;
      end loop;
      return To_String (Result) & LF;
   end Signature_Comment;

   procedure Emit
     (Spec_Path, Program, Root_Name, Signature : String;
      Digest : CuBit.Result_Signatures.Identity;
      Success : out Boolean; Detail : out Ada.Strings.Unbounded.Unbounded_String)
   is
      Body_Path : constant String := Spec_Path (Spec_Path'First .. Spec_Path'Last - 1) & "b";
      Item : Type_Codecs.Generated;
   begin
      Success := True;
      Detail := Null_Unbounded_String;
      if Root_Name'Length = 0 then
         Write (Spec_Path,
                Header &
                "--  " & Program & " declares no typed process result (outcome is Unix_Exit)." & LF &
                "pragma Ada_2022;" & LF & LF &
                "package Process_Result with SPARK_Mode, Pure, Elaborate_Body is" & LF &
                "end Process_Result;" & LF);
         Write (Body_Path,
                Header &
                "pragma Ada_2022;" & LF & LF &
                "package body Process_Result with SPARK_Mode is" & LF &
                "end Process_Result;" & LF);
         return;
      end if;
      Type_Codecs.Generate (Signature, Root_Name, Item, Success, Detail);
      if not Success then
         return;
      end if;
      declare
         Root_Type : constant String := To_String (Item.Root_Type);
      begin
         Write
           (Spec_Path,
            Header &
            "--  Typed process result of " & Program & ": one " & Root_Name & "," & LF &
            "--  published to the launcher-owned result page before clean exit." & LF &
            "--  Signature (.cubit.result), SHA-256" & LF &
            "--  " & Digest_Text (Digest) & ":" & LF &
            Signature_Comment (Signature) &
            "pragma Ada_2022;" & LF &
            (if Item.Integer_Field then "with Interfaces;" & LF else "") &
            "with " & Readers & ";" & LF &
            "with " & Writers & ";" & LF &
            "with CuBit.Result_Signatures;" & LF & LF &
            "package Process_Result with SPARK_Mode is" & LF &
            "   subtype Text is " & Readers & ".Text;" & LF &
            "   function To_Text (Source : String) return Text renames " & Writers & ".To_Text;" & LF &
            To_String (Item.Spec) & LF &
            "   Identity : constant CuBit.Result_Signatures.Identity :=" & LF &
            Digest_Aggregate (Digest) & LF & LF &
            "   procedure Encode" & LF &
            "     (Item : " & Root_Type & "; Target : out String; Length : out Natural; Success : out Boolean)" & LF &
            "   with Global => null, Always_Terminates," & LF &
            "        Pre  => Target'First = 1 and then Target'Length >= " & Writers & ".Maximum_Canonical," & LF &
            "        Post => Length <= Target'Length;" & LF & LF &
            "   --  Write Item into the launcher's lent result page without exiting." & LF &
            "   procedure Publish (Item : " & Root_Type & "; Published : out Boolean)" & LF &
            "   with SPARK_Mode => Off;" & LF & LF &
            "   --  Publish Item and exit cleanly with status 0." & LF &
            "   procedure Return_Value (Item : " & Root_Type & ")" & LF &
            "   with SPARK_Mode => Off, No_Return;" & LF &
            "end Process_Result;" & LF);
         Write
           (Body_Path,
            Header &
            "pragma Ada_2022;" & LF &
            (if Item.Integer_Read and then not Item.Integer_Field then "with Interfaces;" & LF else "") &
            "with CuBit.Process_Results;" & LF & LF &
            "package body Process_Result with SPARK_Mode is" & LF &
            "   package W renames " & Writers & ";" & LF & LF &
            To_String (Item.Writer_Bodies) &
            "   procedure Encode" & LF &
            "     (Item : " & Root_Type & "; Target : out String; Length : out Natural; Success : out Boolean) is" & LF &
            "   begin" & LF &
            "      Target := [others => ' '];" & LF &
            "      Length := 0;" & LF &
            "      Success := True;" & LF &
            "      " & To_String (Item.Root_Writer) & " (Target, Length, Success, Item);" & LF &
            "      if not Success then" & LF &
            "         Length := 0;" & LF &
            "      end if;" & LF &
            "   end Encode;" & LF & LF &
            "   procedure Publish (Item : " & Root_Type & "; Published : out Boolean)" & LF &
            "   with SPARK_Mode => Off" & LF &
            "   is" & LF &
            "      Buffer : String (1 .. W.Maximum_Canonical);" & LF &
            "      Length : Natural;" & LF &
            "      Encoded : Boolean;" & LF &
            "   begin" & LF &
            "      Published := False;" & LF &
            "      Encode (Item, Buffer, Length, Encoded);" & LF &
            "      if Encoded and then Length > 0 then" & LF &
            "         CuBit.Process_Results.Publish (Identity, Buffer (1 .. Length), Published);" & LF &
            "      end if;" & LF &
            "   end Publish;" & LF & LF &
            "   procedure Return_Value (Item : " & Root_Type & ")" & LF &
            "   with SPARK_Mode => Off" & LF &
            "   is" & LF &
            "      Published : Boolean;" & LF &
            "   begin" & LF &
            "      Publish (Item, Published);" & LF &
            "      if Published then" & LF &
            "         null;" & LF &
            "      end if;" & LF &
            "      CuBit.Process_Results.Exit_Success;" & LF &
            "   end Return_Value;" & LF &
            "end Process_Result;" & LF);
      end;
   end Emit;
end Result_Bindings;
