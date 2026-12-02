pragma Ada_2022;
with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Startup_Tables;
with Platform_Pool_ABI;

package body CuBit.ACPI_Windows.Launch with SPARK_Mode => Off is

   package ST renames CuBit.Startup_Tables;
   package HS renames CuBit.Handles.Startup;
   package Labels renames CuBit.ACPI_Hardware_Authority;
   use type Labels.Declared_Source;
   use type CuBit.Handles.ABI.Kind;

   --  The port space's size (ports 0 .. 65535).
   Port_Space : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Port_Count'Last);

   function Named (Label : String) return Grant is
      Empty  : constant Grant := (others => <>);
      Result : Grant := (others => <>);
   begin
      if CuBit.Startup_State.Granted (Label, ST.ACPI_Hardware) = ST.No_Handle then
         return Empty;
      end if;
      for K in Labels.IO_Window_Number loop
         declare
            Found : constant HS.Optional_IO_Ports :=
              HS.Optional_IO_Ports_Named (Labels.IO_Label (Label, K));
         begin
            exit when not Found.Present;
            declare
               What : constant CuBit.Handles.IPC.Description :=
                 CuBit.Handles.IPC.Describe (Found.Value);
            begin
               if not What.Current
                 or else What.Kind /= CuBit.Handles.ABI.IO_Ports
                 or else not (What.Held.Read and then What.Held.Write)
                 or else What.Object >= Port_Space
                 or else What.Parameter not in 1 .. Port_Space - What.Object
               then
                  return Empty;
               end if;
               Result.IO (K) :=
                 (Ports => Found.Value,
                  First => Port_Number (What.Object),
                  Count => Port_Count (What.Parameter));
               Result.IO_Used := K;
            end;
         end;
      end loop;
      --  The firmware-memory windows: whole pages the kernel's capability
      --  covers, tagged as firmware memory, readable, and writable exactly
      --  when its kind is (PCI configuration never is).
      for K in Labels.Memory_Window_Number loop
         declare
            Found : constant HS.Optional_Device_Memory :=
              HS.Optional_Device_Memory_Named (Labels.Memory_Label (Label, K));
         begin
            exit when not Found.Present;
            declare
               What : constant CuBit.Handles.IPC.Description :=
                 CuBit.Handles.IPC.Describe (Found.Value);
            begin
               if not What.Current
                 or else What.Kind /= CuBit.Handles.ABI.Device_Memory
                 or else not CuBit.ACPI_Memory_Classes.Admits
                               (What.Authority_Tag, What.Object, What.Parameter)
                 or else not What.Held.Read
                 or else What.Held.Write /= CuBit.ACPI_Memory_Classes.Writable_Of
                                              (CuBit.ACPI_Memory_Classes.Kind_Of (What.Authority_Tag))
               then
                  return Empty;
               end if;
               Result.Memory (K) :=
                 (Memory     => Found.Value,
                  First_Page => What.Object / Page_Bytes,
                  Pages      => What.Parameter / Page_Bytes,
                  Kind       => CuBit.ACPI_Memory_Classes.Kind_Of (What.Authority_Tag),
                  Cache      => CuBit.ACPI_Memory_Classes.Cache_Of
                                  (CuBit.ACPI_Memory_Classes.Kind_Of (What.Authority_Tag)));
               Result.Memory_Used := K;
            end;
         end;
      end loop;
      --  The declared entry holds the first window's handle: a grant is
      --  never empty (an I/O or a memory window), and is all or nothing.
      if Labels.Declared_Holds (Result.IO_Used, Result.Memory_Used) = Labels.No_Window
        or else not Well_Formed (Result)
      then
         return Empty;
      end if;
      --  The SCI line: exactly one legacy line, readable, not delegable.
      --  Anything else leaves it absent, never the windows.
      declare
         Found : constant HS.Optional_Interrupt :=
           HS.Optional_Interrupt_Named (Labels.SCI_Label (Label));
      begin
         if Found.Present then
            declare
               What : constant CuBit.Handles.IPC.Description :=
                 CuBit.Handles.IPC.Describe (Found.Value);
            begin
               if What.Current
                 and then What.Kind = CuBit.Handles.ABI.Interrupt
                 and then What.Held.Read and then not What.Held.Grant
                 and then What.Parameter = 1
                 and then What.Object in Interrupt_Line_ABI.First_Vector ..
                                         Interrupt_Line_ABI.Last_Vector
               then
                  Result.SCI := (Present => True, Line => Found.Value,
                                 Vector => Interrupt_Line_ABI.Line_Vector (What.Object));
               end if;
            end;
         end if;
      end;
      --  The platform-register pool: a Device_Memory capability tagged with
      --  Platform_Pool_ABI.Platform_Pool_Tag, read-write without grant.
      declare
         use type CuBit.Handles.Rights;
         Found : constant HS.Optional_Device_Memory :=
           HS.Optional_Device_Memory_Named (Labels.Pool_Label (Label));
      begin
         if Found.Present then
            declare
               What : constant CuBit.Handles.IPC.Description :=
                 CuBit.Handles.IPC.Describe (Found.Value);
            begin
               if What.Current
                 and then What.Kind = CuBit.Handles.ABI.Device_Memory
                 and then What.Authority_Tag = Platform_Pool_ABI.Platform_Pool_Tag
                 and then What.Held = CuBit.Handles.Read_Write
               then
                  Result.Pool := (Present => True, Memory => Found.Value);
               end if;
            end;
         end if;
      end;
      return Result;
   end Named;

end CuBit.ACPI_Windows.Launch;
