-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
package body Image_Share_Policy with SPARK_Mode => On is

   procedure Total_Pages (K : Key; Pages : out Page_Count; Fits : out Boolean) is
      Sum : Unsigned_64 := 0;
      One : Unsigned_64;
   begin
      Pages := 0;
      Fits := True;
      for I in 1 .. K.Count loop
         pragma Loop_Invariant (Sum <= Page_Count'Last);
         pragma Loop_Invariant (Fits);
         pragma Loop_Invariant (if I > 1 then Sum > 0);
         One := Pages_Of (K.Segments (I));
         if One > Page_Count'Last - Sum then
            Fits := False;
            return;
         end if;
         Sum := Sum + One;
         pragma Assert (One > 0);
      end loop;
      Pages := Sum;
   end Total_Pages;

   procedure Plan_Fault
     (K          : Key;
      Address    : Unsigned_64;
      Kind       : Access_Kind;
      Decision   : out Fault_Decision;
      Base_VA    : out Unsigned_64;
      First_Page : out Page_Count;
      Count      : out Page_Count;
      Executable : out Boolean)
   is
      Seg_Base : Page_Count := 0;
      Page_Addr : constant Unsigned_64 := Address - (Address mod Page_Bytes);
      Span : Unsigned_64;
      Offset_In_Seg : Unsigned_64;
      Cluster_Start : Unsigned_64;
      Remaining : Unsigned_64;
      Window_Pages : Unsigned_64;
   begin
      Decision := Outside_Image;
      Base_VA := 0;
      First_Page := 0;
      Count := 0;
      Executable := False;

      for I in 1 .. K.Count loop
         pragma Loop_Invariant (Seg_Base <= Page_Count'Last);
         declare
            Seg : Segment renames K.Segments (I);
         begin
            Span := Pages_Of (Seg);
            if Span > Page_Count'Last - Seg_Base then
               return;
            end if;
            if Page_Addr >= Seg.Address
              and then (Page_Addr - Seg.Address) / Page_Bytes < Span
            then
               if Kind = Write_Access then
                  Decision := Permission_Denied;
                  return;
               elsif Kind = Execute_Access and then not Seg.Executable then
                  Decision := Permission_Denied;
                  return;
               end if;

               Offset_In_Seg := (Page_Addr - Seg.Address) / Page_Bytes;
               Cluster_Start := (Offset_In_Seg / Cluster_Pages) * Cluster_Pages;
               Remaining := Span - Cluster_Start;
               Window_Pages := (if Remaining > Cluster_Pages then Cluster_Pages else Remaining);

               pragma Assert (Cluster_Start <= Offset_In_Seg);
               pragma Assert (Offset_In_Seg < Cluster_Start + Window_Pages);
               pragma Assert (Cluster_Start + Window_Pages <= Span);

               Base_VA := Seg.Address + Cluster_Start * Page_Bytes;
               First_Page := Seg_Base + Cluster_Start;
               Count := Window_Pages;
               Executable := Seg.Executable;
               Decision := Map_Cluster;
               return;
            end if;
            Seg_Base := Seg_Base + Span;
         end;
      end loop;
   end Plan_Fault;

   procedure Join (Users : in out User_Count; Joined : out Boolean) is
   begin
      Joined := Users < User_Count'Last;
      if Joined then
         Users := Users + 1;
      end if;
   end Join;

   procedure Leave (Users : in out User_Count; Last : out Boolean) is
   begin
      Users := Users - 1;
      Last := Users = 0;
   end Leave;

   procedure Release_Step
     (Users       : in out User_Count;
      Published   : Boolean;
      Image_Pages : Page_Count;
      Budget      : Page_Count;
      Action      : out Release_Action)
   is
   begin
      Users := Users - 1;
      if Users > 0 then
         Action := Keep_Active;
      elsif Published and then Budget > 0
        and then Image_Pages > 0 and then Image_Pages <= Budget
      then
         Action := Retain_Cached;
      else
         Action := Free_Now;
      end if;
   end Release_Step;

end Image_Share_Policy;
