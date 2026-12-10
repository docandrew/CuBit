--  The Linux preview starts no programs: a Linux-hosted stand-in, not
--  CuBit. Program interfaces appear only where CuBit's procmgr describes
--  them (native/ccl_launcher.adb).
package body CCL_Launcher is
   procedure Programs (Items : out Program_Array; Count : out Program_Count; More : out Boolean) is
   begin
      Items := [others => (others => <>)];
      Count := 0;
      More := False;
   end Programs;

   procedure Check (Name : String; Item : out Program) is
      Text : constant String := "the Linux preview starts no CuBit programs";
   begin
      Item := (others => <>);
      Item.Length := Natural'Min (Name'Length, MAXIMUM_NAME);
      Item.Name (1 .. Item.Length) := Name (Name'First .. Name'First + Item.Length - 1);
      Item.State := Refused;
      Item.Why (1 .. Text'Length) := Text;
      Item.Why_Length := Text'Length;
   end Check;

   procedure Start
     (Name : String; Description : PD.Signature; V : PD.Values;
      Started_As : out Run; Result : out Start_Result;
      Why : out String; Why_Length : out Natural;
      Parameters : String := "";
      Expect_Result : Boolean := False;
      Result_Identity : CuBit.Result_Signatures.Identity := [others => 0])
   is
      pragma Unreferenced (Name, Description, V, Parameters, Expect_Result, Result_Identity);
      Text : constant String := "the Linux preview starts no CuBit programs";
   begin
      Started_As := (others => <>);
      Result := Not_Available;
      Why := [others => ' '];
      Why (Why'First .. Why'First + Text'Length - 1) := Text;
      Why_Length := Text'Length;
   end Start;

   procedure Start_Direct
     (Name : String; Description : out PD.Signature;
      Started_As : out Run; Result : out Start_Result;
      Why : out String; Why_Length : out Natural)
   is
      pragma Unreferenced (Name);
      Text : constant String := "the Linux preview starts no CuBit programs";
   begin
      Description := (others => <>);
      Started_As := (others => <>);
      Result := Not_Available;
      Why := [others => ' '];
      Why (Why'First .. Why'First + Text'Length - 1) := Text;
      Why_Length := Text'Length;
   end Start_Direct;

   procedure Start_Build
     (Component_Path : String;
      Build_ID       : out Interfaces.Unsigned_64;
      Started        : out Boolean;
      Why            : out String;
      Why_Length     : out Natural)
   is
      pragma Unreferenced (Component_Path);
      Text : constant String := "ccl-build runs natively on CuBit (not in the Linux preview)";
   begin
      Build_ID := 0;
      Started := False;
      Why := [others => ' '];
      Why (Why'First .. Why'First + Text'Length - 1) := Text;
      Why_Length := Text'Length;
   end Start_Build;

   procedure Poll_Build
     (Build_ID          : Interfaces.Unsigned_64;
      Done              : out Boolean;
      Exit_Code         : out Interfaces.Integer_64;
      Executable        : out String;
      Executable_Length : out Natural;
      Digest            : out String;
      Digest_Length     : out Natural)
   is
      pragma Unreferenced (Build_ID);
   begin
      Done := True;
      Exit_Code := -1;
      Executable := [others => ' '];
      Executable_Length := 0;
      Digest := [others => ' '];
      Digest_Length := 0;
   end Poll_Build;

   procedure Poll (Item : Run; Ended : out Boolean; How : out Ending) is
      pragma Unreferenced (Item);
   begin
      Ended := True;
      How := (others => <>);
   end Poll;

   procedure Read_Result
     (Item   : Run;
      Value  : out String;
      Length : out Natural;
      State  : out CuBit.Process_Result_Buffers.Buffer_State)
   is
      pragma Unreferenced (Item);
   begin
      Value := [others => ' '];
      Length := 0;
      State := CuBit.Process_Result_Buffers.Empty;
   end Read_Result;

   procedure Release (Item : Run) is null;
end CCL_Launcher;
