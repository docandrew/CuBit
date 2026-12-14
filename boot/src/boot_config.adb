------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Scanner; use CCL.Scanner;

package body Boot_Config with SPARK_Mode is

   procedure Read_Quoted
     (S      : String;
      Pos    : in out Positive;
      Buf    : out String;
      Length : out Natural;
      OK     : out Boolean)
   with Pre  => S'First = 1 and then S'Length in 1 .. Max_Source_Bytes
                and then Pos <= S'Length + 1
                and then Buf'First = 1 and then Buf'Length <= Max_Path_Length,
        Post => Pos >= Pos'Old and then Pos <= S'Length + 1
                and then Length <= Buf'Length
                and then (if OK then Pos > Pos'Old)
   is
   begin
      Buf := [others => ' '];
      Length := 0;
      Expect_Char (S, Pos, '"', OK);
      if not OK then
         return;
      end if;
      while Pos <= S'Length loop
         pragma Loop_Invariant (Pos in Pos'Loop_Entry .. S'Length + 1);
         pragma Loop_Invariant (Length <= Buf'Length);
         if S (Pos) = '"' then
            Pos := Pos + 1;
            OK := True;
            return;
         elsif S (Pos) = '\' then
            Pos := Pos + 1;
            if Pos > S'Length then
               OK := False;
               return;
            end if;
            if S (Pos) /= '\' and then S (Pos) /= '"' then
               OK := False;
               return;
            end if;
            if Length = Buf'Length then
               OK := False;
               return;
            end if;
            Length := Length + 1;
            Buf (Length) := S (Pos);
            Pos := Pos + 1;
         elsif Character'Pos (S (Pos)) < 32 or else Character'Pos (S (Pos)) > 126 then
            OK := False;
            return;
         else
            if Length = Buf'Length then
               OK := False;
               return;
            end if;
            Length := Length + 1;
            Buf (Length) := S (Pos);
            Pos := Pos + 1;
         end if;
      end loop;
      OK := False;
   end Read_Quoted;

   procedure Parse_Generation
     (S     : String;
      Pos   : in out Positive;
      Entry_Out : out Generation_Entry;
      OK    : out Boolean)
   with Pre  => S'First = 1 and then S'Length in 1 .. Max_Source_Bytes
                and then Pos <= S'Length + 1,
        Post => Pos >= Pos'Old and then Pos <= S'Length + 1
                and then (if OK then Entry_Out.Number > 0
                                and then Entry_Out.Kernel.Length > 0
                                and then Entry_Out.Initrd.Length > 0
                                and then (if Entry_Out.Has_Kernel_SHA256 then
                                            Is_Lower_Hex (Entry_Out.Kernel_SHA256))
                                and then (if Entry_Out.Has_Kernel_Raw_SHA256 then
                                            Is_Lower_Hex (Entry_Out.Kernel_Raw_SHA256))
                                and then (if Entry_Out.Has_Initrd_SHA256 then
                                            Is_Lower_Hex (Entry_Out.Initrd_SHA256))
                                and then (if Entry_Out.Has_Initrd_Raw_SHA256 then
                                            Is_Lower_Hex (Entry_Out.Initrd_Raw_SHA256))
                                and then (if Entry_Out.Has_Extra_SHA256 then
                                            Is_Lower_Hex (Entry_Out.Extra_SHA256)))
   is
      Num   : Unsigned_32;
      First : Positive;
      Last  : Natural;
      Field_OK : Boolean;
      Prev_Pos : Positive;
   begin
      Entry_Out := (others => <>);
      Read_U32 (S, Pos, Num, OK);
      if not OK or else Num = 0 then
         OK := False;
         return;
      end if;
      Entry_Out.Number := Num;

      loop
         pragma Loop_Invariant (Pos in Pos'Loop_Entry .. S'Length + 1);
         pragma Loop_Invariant
           (if Entry_Out.Has_Kernel_SHA256 then Is_Lower_Hex (Entry_Out.Kernel_SHA256));
         pragma Loop_Invariant
           (if Entry_Out.Has_Kernel_Raw_SHA256 then Is_Lower_Hex (Entry_Out.Kernel_Raw_SHA256));
         pragma Loop_Invariant
           (if Entry_Out.Has_Initrd_SHA256 then Is_Lower_Hex (Entry_Out.Initrd_SHA256));
         pragma Loop_Invariant
           (if Entry_Out.Has_Initrd_Raw_SHA256 then Is_Lower_Hex (Entry_Out.Initrd_Raw_SHA256));
         pragma Loop_Invariant
           (if Entry_Out.Has_Extra_SHA256 then Is_Lower_Hex (Entry_Out.Extra_SHA256));
         Prev_Pos := Pos;
         Skip_Whitespace (S, Pos);
         if Pos > S'Length then
            OK := False;
            return;
         end if;
         if S (Pos) = ')' then
            Pos := Pos + 1;
            OK := Entry_Out.Kernel.Length > 0 and then Entry_Out.Initrd.Length > 0;
            return;
         end if;

         Expect_Char (S, Pos, '(', Field_OK);
         if not Field_OK then
            OK := False;
            return;
         end if;
         Read_Atom (S, Pos, First, Last, Field_OK);
         if not Field_OK then
            OK := False;
            return;
         end if;

         if Span_Equals (S, First, Last, "kernel") then
            Read_Quoted (S, Pos, Entry_Out.Kernel.Data, Entry_Out.Kernel.Length, Field_OK);
         elsif Span_Equals (S, First, Last, "initrd") then
            Read_Quoted (S, Pos, Entry_Out.Initrd.Data, Entry_Out.Initrd.Length, Field_OK);
         elsif Span_Equals (S, First, Last, "label") then
            Read_Quoted (S, Pos, Entry_Out.Label.Data, Entry_Out.Label.Length, Field_OK);
         elsif Span_Equals (S, First, Last, "extra-module") then
            Read_Quoted
              (S, Pos, Entry_Out.Extra_Module_Path.Data,
               Entry_Out.Extra_Module_Path.Length, Field_OK);
            if Field_OK then
               Read_Quoted
                 (S, Pos, Entry_Out.Extra_Module_Name.Data,
                  Entry_Out.Extra_Module_Name.Length, Field_OK);
            end if;
            if Field_OK
              and then (Entry_Out.Extra_Module_Path.Length = 0
                        or else Entry_Out.Extra_Module_Name.Length = 0)
            then
               Field_OK := False;
            end if;
         elsif Span_Equals (S, First, Last, "kernel-sha256") then
            declare
               Hex_Buf : String (1 .. SHA256_Hex_Length);
               Hex_Len : Natural;
            begin
               Read_Quoted (S, Pos, Hex_Buf, Hex_Len, Field_OK);
               if Field_OK and then Hex_Len = SHA256_Hex_Length
                 and then Is_Lower_Hex (Hex_Buf)
               then
                  Entry_Out.Kernel_SHA256 := Hex_Buf;
                  Entry_Out.Has_Kernel_SHA256 := True;
               else
                  Field_OK := False;
               end if;
            end;
         elsif Span_Equals (S, First, Last, "kernel-raw-sha256") then
            declare
               Hex_Buf : String (1 .. SHA256_Hex_Length);
               Hex_Len : Natural;
            begin
               Read_Quoted (S, Pos, Hex_Buf, Hex_Len, Field_OK);
               if Field_OK and then Hex_Len = SHA256_Hex_Length
                 and then Is_Lower_Hex (Hex_Buf)
               then
                  Entry_Out.Kernel_Raw_SHA256 := Hex_Buf;
                  Entry_Out.Has_Kernel_Raw_SHA256 := True;
               else
                  Field_OK := False;
               end if;
            end;
         elsif Span_Equals (S, First, Last, "initrd-sha256") then
            declare
               Hex_Buf : String (1 .. SHA256_Hex_Length);
               Hex_Len : Natural;
            begin
               Read_Quoted (S, Pos, Hex_Buf, Hex_Len, Field_OK);
               if Field_OK and then Hex_Len = SHA256_Hex_Length
                 and then Is_Lower_Hex (Hex_Buf)
               then
                  Entry_Out.Initrd_SHA256 := Hex_Buf;
                  Entry_Out.Has_Initrd_SHA256 := True;
               else
                  Field_OK := False;
               end if;
            end;
         elsif Span_Equals (S, First, Last, "initrd-raw-sha256") then
            declare
               Hex_Buf : String (1 .. SHA256_Hex_Length);
               Hex_Len : Natural;
            begin
               Read_Quoted (S, Pos, Hex_Buf, Hex_Len, Field_OK);
               if Field_OK and then Hex_Len = SHA256_Hex_Length
                 and then Is_Lower_Hex (Hex_Buf)
               then
                  Entry_Out.Initrd_Raw_SHA256 := Hex_Buf;
                  Entry_Out.Has_Initrd_Raw_SHA256 := True;
               else
                  Field_OK := False;
               end if;
            end;
         elsif Span_Equals (S, First, Last, "extra-module-sha256") then
            declare
               Hex_Buf : String (1 .. SHA256_Hex_Length);
               Hex_Len : Natural;
            begin
               Read_Quoted (S, Pos, Hex_Buf, Hex_Len, Field_OK);
               if Field_OK and then Hex_Len = SHA256_Hex_Length
                 and then Is_Lower_Hex (Hex_Buf)
               then
                  Entry_Out.Extra_SHA256 := Hex_Buf;
                  Entry_Out.Has_Extra_SHA256 := True;
               else
                  Field_OK := False;
               end if;
            end;
         elsif Span_Equals (S, First, Last, "security-version") then
            Read_U32 (S, Pos, Entry_Out.Security_Version, Field_OK);
         else
            OK := False;
            return;
         end if;

         if not Field_OK then
            OK := False;
            return;
         end if;
         Expect_Char (S, Pos, ')', Field_OK);
         if not Field_OK or else Pos <= Prev_Pos then
            OK := False;
            return;
         end if;
      end loop;
   end Parse_Generation;

   function Find_Generation (Config : Manifest; Number : Unsigned_32) return Natural is
   begin
      for I in 1 .. Config.Count loop
         if Config.Generations (I).Number = Number then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Generation;

   procedure Parse
     (Source : String;
      Config : out Manifest;
      Status : out Parse_Status)
   is
      Pos      : Positive := 1;
      Prev_Pos : Positive;
      OK       : Boolean;
      First    : Positive;
      Last     : Natural;
      Has_Def  : Boolean := False;
   begin
      Config := (others => <>);
      if Source'Length = 0 then
         Status := Bad_Syntax;
         return;
      end if;

      Expect_Char (Source, Pos, '(', OK);
      if not OK then
         Status := Bad_Syntax;
         return;
      end if;

      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "cubit-boot") then
         Status := Bad_Header;
         return;
      end if;

      Read_Atom (Source, Pos, First, Last, OK);
      if not OK or else not Span_Equals (Source, First, Last, "v1") then
         Status := Bad_Header;
         return;
      end if;

      loop
         pragma Loop_Invariant (Pos in 1 .. Source'Length + 1);
         pragma Loop_Invariant
           (for all I in 1 .. Config.Count =>
              (if Config.Generations (I).Has_Kernel_SHA256 then
                 Is_Lower_Hex (Config.Generations (I).Kernel_SHA256))
              and then
              (if Config.Generations (I).Has_Initrd_SHA256 then
                 Is_Lower_Hex (Config.Generations (I).Initrd_SHA256))
              and then
              (if Config.Generations (I).Has_Kernel_Raw_SHA256 then
                 Is_Lower_Hex (Config.Generations (I).Kernel_Raw_SHA256))
              and then
              (if Config.Generations (I).Has_Initrd_Raw_SHA256 then
                 Is_Lower_Hex (Config.Generations (I).Initrd_Raw_SHA256))
              and then
              (if Config.Generations (I).Has_Extra_SHA256 then
                 Is_Lower_Hex (Config.Generations (I).Extra_SHA256)));
         Prev_Pos := Pos;
         Skip_Whitespace (Source, Pos);
         if Pos > Source'Length then
            Config := (others => <>);
            Status := Bad_Syntax;
            return;
         end if;
         if Source (Pos) = ')' then
            Pos := Pos + 1;
            exit;
         end if;

         Expect_Char (Source, Pos, '(', OK);
         if not OK then
            Config := (others => <>);
            Status := Bad_Syntax;
            return;
         end if;
         Read_Atom (Source, Pos, First, Last, OK);
         if not OK then
            Config := (others => <>);
            Status := Bad_Syntax;
            return;
         end if;

         if Span_Equals (Source, First, Last, "default") then
            Read_U32 (Source, Pos, Config.Default_Generation, OK);
            if not OK or else Config.Default_Generation = 0 then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Has_Def := True;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "min-generation") then
            Read_U32 (Source, Pos, Config.Min_Generation, OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "timeout") then
            Read_U32 (Source, Pos, Config.Timeout_Seconds, OK);
            if not OK or else Config.Timeout_Seconds > 300 then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "mode") then
            Read_Atom (Source, Pos, First, Last, OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            if Span_Equals (Source, First, Last, "normal") then
               Config.Mode := Normal;
            elsif Span_Equals (Source, First, Last, "converge") then
               Config.Mode := Converge;
            elsif Span_Equals (Source, First, Last, "recovery") then
               Config.Mode := Recovery;
            elsif Span_Equals (Source, First, Last, "self-test") then
               Config.Mode := Self_Test;
            else
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "require-digests") then
            Read_Atom (Source, Pos, First, Last, OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            if Span_Equals (Source, First, Last, "true") then
               Config.Require_Digests := True;
            elsif Span_Equals (Source, First, Last, "false") then
               Config.Require_Digests := False;
            else
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "fast-boot") then
            Read_Atom (Source, Pos, First, Last, OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            if Span_Equals (Source, First, Last, "true") then
               Config.Fast_Boot := True;
            elsif Span_Equals (Source, First, Last, "false") then
               Config.Fast_Boot := False;
            else
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "video-mode") then
            Read_U32 (Source, Pos, Config.Video_Width, OK);
            if not OK or else Config.Video_Width = 0 then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Read_U32 (Source, Pos, Config.Video_Height, OK);
            if not OK or else Config.Video_Height = 0 then
               Config := (others => <>);
               Status := Bad_Value;
               return;
            end if;
            Expect_Char (Source, Pos, ')', OK);
            if not OK then
               Config := (others => <>);
               Status := Bad_Syntax;
               return;
            end if;
         elsif Span_Equals (Source, First, Last, "generation") then
            if Config.Count = Max_Generations then
               Config := (others => <>);
               Status := Too_Many_Generations;
               return;
            end if;
            declare
               Gen : Generation_Entry;
            begin
               Parse_Generation (Source, Pos, Gen, OK);
               if not OK then
                  Config := (others => <>);
                  Status := Bad_Value;
                  return;
               end if;
               Config.Count := Config.Count + 1;
               Config.Generations (Config.Count) := Gen;
            end;
         else
            Config := (others => <>);
            Status := Bad_Value;
            return;
         end if;

         if Pos <= Prev_Pos then
            Config := (others => <>);
            Status := Bad_Syntax;
            return;
         end if;
      end loop;

      Skip_Whitespace (Source, Pos);
      if Pos <= Source'Length then
         Config := (others => <>);
         Status := Bad_Syntax;
         return;
      end if;

      if Config.Count = 0 then
         Config := (others => <>);
         Status := Missing_Generation;
         return;
      end if;

      if not Has_Def then
         Config.Default_Generation := Config.Generations (1).Number;
      end if;

      if Find_Generation (Config, Config.Default_Generation) = 0 then
         Config := (others => <>);
         Status := Default_Not_Found;
         return;
      end if;

      Status := Valid;
   end Parse;

end Boot_Config;
