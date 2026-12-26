with Interfaces;
with CuBit.Barriers;
with CuBit.Introductions;
with Desktop_Async_Worker;

package body Desktop_Endpoints with SPARK_Mode => Off is
   use Interfaces;

   Render_Session : constant CuBit.Handles.Endpoint :=
     (if Startup.Render.Present then Startup.Render.Value else CuBit.Handles.No_Endpoint);

   Clock_Slot         : CuBit.Handles.Endpoint :=
     (if Startup.Clock.Present then Startup.Clock.Value else CuBit.Handles.No_Endpoint);
   Clock_Ready        : Unsigned_32 :=
     (if Startup.Clock.Present then 1 else 0) with Atomic;

   Power_Slot         : CuBit.Handles.Endpoint :=
     (if Startup.Power.Present then Startup.Power.Value else CuBit.Handles.No_Endpoint);
   Power_Ready        : Unsigned_32 :=
     (if Startup.Power.Present then 1 else 0) with Atomic;

   Power_Sources_Slot : CuBit.Handles.Endpoint :=
     (if Startup.Power_Sources.Present then Startup.Power_Sources.Value else CuBit.Handles.No_Endpoint);
   Power_Sources_Ready : Unsigned_32 :=
     (if Startup.Power_Sources.Present then 1 else 0) with Atomic;

   HWKey_Slot         : CuBit.Handles.Endpoint :=
     (if Startup.Hwkey.Present then Startup.Hwkey.Value else CuBit.Handles.No_Endpoint);
   HWKey_Ready        : Unsigned_32 :=
     (if Startup.Hwkey.Present then 1 else 0) with Atomic;

   Late_Started       : Boolean := False;

   function Read_Slot
     (Ready : Unsigned_32;
      Slot  : CuBit.Handles.Endpoint) return CuBit.Handles.Endpoint
   is
   begin
      if Ready = 0 then
         return CuBit.Handles.No_Endpoint;
      end if;
      CuBit.Barriers.Read_Barrier;
      return Slot;
   end Read_Slot;

   function Clock_Service return CuBit.Handles.Endpoint is
     (Read_Slot (Clock_Ready, Clock_Slot));
   function Power_Service return CuBit.Handles.Endpoint is
     (Read_Slot (Power_Ready, Power_Slot));
   function Power_Sources return CuBit.Handles.Endpoint is
     (Read_Slot (Power_Sources_Ready, Power_Sources_Slot));
   function HWKey_Service return CuBit.Handles.Endpoint is
     (Read_Slot (HWKey_Ready, HWKey_Slot));
   function Render return CuBit.Handles.Endpoint is (Render_Session);

   procedure On_Clock_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if CuBit.Handles.Valid (Value) then
         Clock_Slot := Value;
         CuBit.Barriers.Write_Barrier;
         Clock_Ready := 1;
         Desktop_Async_Worker.Wake_Main;
      end if;
   end On_Clock_Arrived;

   procedure On_Power_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if CuBit.Handles.Valid (Value) then
         Power_Slot := Value;
         CuBit.Barriers.Write_Barrier;
         Power_Ready := 1;
         Desktop_Async_Worker.Wake_Main;
      end if;
   end On_Power_Arrived;

   procedure On_Power_Sources_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if CuBit.Handles.Valid (Value) then
         Power_Sources_Slot := Value;
         CuBit.Barriers.Write_Barrier;
         Power_Sources_Ready := 1;
         Desktop_Async_Worker.Wake_Main;
      end if;
   end On_Power_Sources_Arrived;

   procedure On_HWKey_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if CuBit.Handles.Valid (Value) then
         HWKey_Slot := Value;
         CuBit.Barriers.Write_Barrier;
         HWKey_Ready := 1;
         Desktop_Async_Worker.Wake_Main;
      end if;
   end On_HWKey_Arrived;

   procedure Start_Late_Introductions is
      Clock_OK  : Boolean := False;
      Power_OK  : Boolean := False;
      Source_OK : Boolean := False;
      HWKey_OK  : Boolean := False;
   begin
      if Late_Started then
         return;
      end if;
      Late_Started := True;
      if Clock_Ready = 0 and then CuBit.Introductions.Awaitable ("clock") then
         CuBit.Introductions.In_Background ("clock", On_Clock_Arrived'Access, Clock_OK);
      end if;
      if Power_Ready = 0 and then CuBit.Introductions.Awaitable ("power") then
         CuBit.Introductions.In_Background ("power", On_Power_Arrived'Access, Power_OK);
      end if;
      if Power_Sources_Ready = 0 and then CuBit.Introductions.Awaitable ("power-sources") then
         CuBit.Introductions.In_Background ("power-sources", On_Power_Sources_Arrived'Access, Source_OK);
      end if;
      if HWKey_Ready = 0 and then CuBit.Introductions.Awaitable ("hwkey") then
         CuBit.Introductions.In_Background ("hwkey", On_HWKey_Arrived'Access, HWKey_OK);
      end if;
      pragma Unreferenced (Clock_OK, Power_OK, Source_OK, HWKey_OK);
   end Start_Late_Introductions;
end Desktop_Endpoints;
