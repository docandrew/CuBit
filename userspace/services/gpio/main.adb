pragma Ada_2022;
with CuBit.Foundation.Driver;
with CuBit.Foundation.Lifecycle;
with GPIO_Main_Entry;
with Startup;
pragma Elaborate_All (Startup);

procedure Main is
   package GPIO_Entry is new GPIO_Main_Entry (Startup.Parent);

   package GPIO_Driver is new CuBit.Foundation.Driver
     (Service_Role              => GPIO_Entry.GPIO_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => True,
      Readiness                 => CuBit.Foundation.Lifecycle.Custom_Report,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Wait_Retained,
      Probe_And_Init            => GPIO_Entry.Probe_And_Init,
      Send_Readiness            => GPIO_Entry.Send_Readiness,
      On_IRQ                    => GPIO_Entry.On_IRQ,
      Can_Poll_Request          => GPIO_Entry.Can_Poll_Request,
      Handle_Request            => GPIO_Entry.Handle_Request,
      On_Event                  => GPIO_Entry.On_Event,
      Tick                      => GPIO_Entry.Tick,
      Next_Deadline             => GPIO_Entry.Next_Deadline,
      Quiesce                   => GPIO_Entry.Quiesce);
begin
   GPIO_Driver.Run (Devmgr => Startup.Ready, Registration => Startup.Registration);
end Main;
