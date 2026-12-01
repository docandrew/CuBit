------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Who a window's owner is, for its task button (UI-061): procmgr's
--  Describe (CuBit.App_Names), asked asynchronously, one at a time.
--
--  @description
--  procmgr answers with the app name and identity the owner's executable
--  declared in its signed identity section. Desktop submits and takes the
--  completion in its event loop; it never waits for procmgr (procmgr never
--  calls Desktop, so the request goes down the IPC graph). The answer is
--  checked again here (CuBit.App_Names.Valid_Name) before Desktop shows it.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.App_Names;
with CuBit.Process_IDs;

package Desktop_App_Describe is
   package AN renames CuBit.App_Names;

   procedure Initialize;
   function Ready return Boolean;
   function Unavailable return Boolean;

   type Answer is record
      Owner : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
      Known : Boolean := False;
      Name : String (1 .. AN.Maximum_Name_Bytes) := [others => ' '];
      Name_Length : AN.Name_Length := 0;
      Identity : String (1 .. AN.Maximum_Identity_Bytes) := [others => ' '];
      Identity_Length : AN.Identity_Length := 0;
   end record;

   procedure Describe (Owner : CuBit.Process_IDs.Process_ID; Result : out Answer);
end Desktop_App_Describe;
