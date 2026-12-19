------------------------------------------------------------------------------
--  CuBit Models (models.app) — Scalable Library Catalog Model
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Normalized model metadata, case-insensitive search, Downloaded filtering,
--  and sorting (Name, Size, Interface/Task) for the Models Library tab.
------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Adapter;
with Models.Policy;
with Models_Client;

package Models_Library is

   Max_Items : constant := 64;

   type Sort_Field is
     (Sort_Name, Sort_Interface, Sort_Publisher, Sort_Size, Sort_Privacy, Sort_Downloaded);
   type View_Mode is (View_Table, View_Grid);

   type Library_Item is record
      Raw_Id       : String (1 .. 64)  := [others => ' '];
      Raw_Id_N     : Natural := 0;
      Name         : String (1 .. 48)  := [others => ' '];
      Name_N       : Natural := 0;
      Publisher    : String (1 .. 40)  := [others => ' '];
      Pub_N        : Natural := 0;
      Release_Date : String (1 .. 16)  := [others => ' '];
      Date_N       : Natural := 0;
      License      : String (1 .. 24)  := [others => ' '];
      Lic_N        : Natural := 0;
      Tasks_Label  : String (1 .. 48)  := [others => ' '];
      Tasks_N      : Natural := 0;
      Primary_Task : String (1 .. 24)  := [others => ' '];
      PTask_N      : Natural := 0;
      Summary      : String (1 .. 128) := [others => ' '];
      Sum_N        : Natural := 0;
      Quant        : String (1 .. 24)  := [others => ' '];
      Quant_N      : Natural := 0;
      Pin          : String (1 .. 32)  := [others => ' '];
      Pin_N        : Natural := 0;
      Mode         : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Locality     : Models.Policy.Locality := Models.Policy.Local_Standard;
      Size_MiB     : Natural := 0;
      Ram_MiB      : Natural := 0;
      Downloaded   : Boolean := False;
      Loaded       : Boolean := False;
      Loadable     : Boolean := False;
      Catalog_Idx  : Natural := 0;
   end record;

   type Item_Array is array (1 .. Max_Items) of Library_Item;
   type Index_Array is array (1 .. Max_Items) of Positive;

   function Raw_Id_Img    (E : Library_Item) return String is (E.Raw_Id (1 .. E.Raw_Id_N));
   function Name_Img      (E : Library_Item) return String is (E.Name (1 .. E.Name_N));
   function Publisher_Img (E : Library_Item) return String is (E.Publisher (1 .. E.Pub_N));
   function Date_Img      (E : Library_Item) return String is (E.Release_Date (1 .. E.Date_N));
   function License_Img   (E : Library_Item) return String is (E.License (1 .. E.Lic_N));
   function Tasks_Img     (E : Library_Item) return String is (E.Tasks_Label (1 .. E.Tasks_N));
   function Primary_Img   (E : Library_Item) return String is (E.Primary_Task (1 .. E.PTask_N));
   function Summary_Img   (E : Library_Item) return String is (E.Summary (1 .. E.Sum_N));
   function Quant_Img     (E : Library_Item) return String is (E.Quant (1 .. E.Quant_N));
   function Pin_Img       (E : Library_Item) return String is (E.Pin (1 .. E.Pin_N));

   function Size_Text (E : Library_Item) return String;

   procedure Build_Items
     (Catalog       : Models_Client.Catalog_List;
      Catalog_Count : Natural;
      Ext_Loaded    : Boolean;
      Ext_Model     : String;
      Items         : out Item_Array;
      Count         : out Natural);

   procedure Filter_And_Sort
     (Items           : Item_Array;
      Count           : Natural;
      Query           : String;
      Sort_By         : Sort_Field;
      Ascending       : Boolean;
      Visible         : out Index_Array;
      Visible_Count   : out Natural);

end Models_Library;
