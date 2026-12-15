------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved bounded parser for declarative /EFI/CUBIT/BOOT.CCL manifests.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Storehouse.Hex;

package Boot_Config with SPARK_Mode, Pure is

   Max_Source_Bytes : constant := 8192;
   Max_Path_Length  : constant := 128;
   Max_Label_Length : constant := 64;
   Max_Generations  : constant := 8;
   SHA256_Hex_Length : constant := Storehouse.Hex.Text_Length;

   subtype SHA256_Hex is Storehouse.Hex.Text;

   function Is_Lower_Hex (S : String) return Boolean is
     (Storehouse.Hex.Is_Name (S));

   subtype Path_Length is Natural range 0 .. Max_Path_Length;
   subtype Label_Length is Natural range 0 .. Max_Label_Length;

   type Path_Text is record
      Length : Path_Length := 0;
      Data   : String (1 .. Max_Path_Length) := [others => ' '];
   end record;

   type Label_Text is record
      Length : Label_Length := 0;
      Data   : String (1 .. Max_Label_Length) := [others => ' '];
   end record;

   type Boot_Mode is (Normal, Converge, Recovery, Self_Test);

   type Generation_Entry is record
      Number            : Unsigned_32           := 0;
      Security_Version  : Unsigned_32           := 0;
      Kernel            : Path_Text             := (others => <>);
      Initrd            : Path_Text             := (others => <>);
      Extra_Module_Path : Path_Text             := (others => <>);
      Extra_Module_Name : Label_Text            := (others => <>);
      Label             : Label_Text            := (others => <>);
      Has_Kernel_SHA256     : Boolean    := False;
      Kernel_SHA256         : SHA256_Hex := [others => '0'];
      Has_Kernel_Raw_SHA256 : Boolean    := False;
      Kernel_Raw_SHA256     : SHA256_Hex := [others => '0'];
      Has_Initrd_SHA256     : Boolean    := False;
      Initrd_SHA256         : SHA256_Hex := [others => '0'];
      Has_Initrd_Raw_SHA256 : Boolean    := False;
      Initrd_Raw_SHA256     : SHA256_Hex := [others => '0'];
      Has_Extra_SHA256      : Boolean    := False;
      Extra_SHA256          : SHA256_Hex := [others => '0'];
   end record;

   subtype Generation_Index is Positive range 1 .. Max_Generations;
   subtype Generation_Count is Natural range 0 .. Max_Generations;
   type Generation_Array is array (Generation_Index) of Generation_Entry;

   type Manifest is record
      Default_Generation : Unsigned_32      := 0;
      Min_Generation     : Unsigned_32      := 0;
      Timeout_Seconds    : Unsigned_32      := 3;
      Mode               : Boot_Mode        := Normal;
      Require_Digests    : Boolean          := False;
      Fast_Boot          : Boolean          := False;
      Video_Width        : Unsigned_32      := 0;
      Video_Height       : Unsigned_32      := 0;
      Count              : Generation_Count := 0;
      Generations        : Generation_Array := [others => <>];
   end record;

   type Parse_Status is
     (Valid,
      Too_Large,
      Bad_Syntax,
      Bad_Header,
      Bad_Value,
      Too_Many_Generations,
      Missing_Generation,
      Default_Not_Found);

   function Status_Image (S : Parse_Status) return String is
     (case S is
        when Valid                => "valid",
        when Too_Large            => "boot.ccl exceeds 8192 bytes",
        when Bad_Syntax           => "invalid CCL syntax in boot.ccl",
        when Bad_Header           => "expected (cubit-boot v1 ...)",
        when Bad_Value            => "invalid field value in boot.ccl",
        when Too_Many_Generations => "more than 8 generations in boot.ccl",
        when Missing_Generation   => "no valid generation entry in boot.ccl",
        when Default_Not_Found    => "default generation not listed in boot.ccl");

   function Mode_Image (M : Boot_Mode) return String is
     (case M is
        when Normal    => "normal",
        when Converge  => "converge",
        when Recovery  => "recovery",
        when Self_Test => "self-test");

   --  Parse a declarative (cubit-boot v1 ...) CCL document into Config.
   --  On any error, Config is cleared and Count = 0.
   procedure Parse
     (Source : String;
      Config : out Manifest;
      Status : out Parse_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Source_Bytes,
        Post => (if Status /= Valid then Config.Count = 0
                 else Config.Count in 1 .. Max_Generations
                      and then (for all I in 1 .. Config.Count =>
                                  (if Config.Generations (I).Has_Kernel_SHA256 then
                                     Is_Lower_Hex (Config.Generations (I).Kernel_SHA256))
                                  and then
                                  (if Config.Generations (I).Has_Kernel_Raw_SHA256 then
                                     Is_Lower_Hex (Config.Generations (I).Kernel_Raw_SHA256))
                                  and then
                                  (if Config.Generations (I).Has_Initrd_SHA256 then
                                     Is_Lower_Hex (Config.Generations (I).Initrd_SHA256))
                                  and then
                                  (if Config.Generations (I).Has_Initrd_Raw_SHA256 then
                                     Is_Lower_Hex (Config.Generations (I).Initrd_Raw_SHA256))
                                  and then
                                  (if Config.Generations (I).Has_Extra_SHA256 then
                                     Is_Lower_Hex (Config.Generations (I).Extra_SHA256)))
                      and then (for some I in 1 .. Config.Count =>
                                  Config.Generations (I).Number = Config.Default_Generation));

   function Find_Generation (Config : Manifest; Number : Unsigned_32) return Natural
   with Post => Find_Generation'Result <= Config.Count
                and then (if Find_Generation'Result > 0 then
                            Config.Generations (Find_Generation'Result).Number = Number);

end Boot_Config;
