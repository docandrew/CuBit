pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Handles;
with CuBit.Launch_Configurations;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Owned_Reservations;
with CuBit.Process_Calls;
with Launch_Configuration;
with Cpio;
with Ram_Device;
with Startup;

procedure Main is
   function toAddr (Value : Unsigned_64) return System.Address is
     (To_Address (Integer_Address (Value)));

   Boot_Image_Bytes : Unsigned_64 := 0;

   --  Release (CuBit.Owned_Reservations.Release) this process's read-only
   --  view of the boot image, a bounded number of pages per call.
   procedure Release_Boot_View is
      Page_Bytes  : constant := CuBit.Owned_Reservations.Page_Bytes;
      Pages       : constant Unsigned_64 := (Boot_Image_Bytes + Page_Bytes - 1) / Page_Bytes;
      Done, Count : Unsigned_64 := 0;
   begin
      while Done < Pages loop
         Count := Unsigned_64'Min (MAX_MAP_INTO_PAGES_PER_CALL, Pages - Done);
         if not CuBit.Owned_Reservations.Release
                  (Launch_Configuration.Boot_Image_Address + Done * Page_Bytes, Count * Page_Bytes)
         then
            debugPrint ("ramdisk: boot image view not released" & ASCII.LF);
            return;
         end if;
         Done := Done + Count;
      end loop;
      debugPrint ("ramdisk: boot image view released" & ASCII.LF);
   end Release_Boot_View;

   procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out CuBit.Block_Requests.Device_State;
      Identity  : out CuBit.Device_Identities.Identity)
   is
      Archive    : Cpio.Archive;
      Valid      : Boolean := False;
      View_OK    : Boolean := False;
      Ready      : Boolean := False;
      Index      : Natural;
      Image      : System.Address;
      Image_Size : Unsigned_64;
      Heap       : Unsigned_64;
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      State     := (Presence => CuBit.Block_Requests.Faulted);
      Identity  := CuBit.Device_Identities.No_Identity;

      --  The boot image devmgr mapped for us, from its launch configuration.
      declare
         Configuration : Launch_Configuration.Boot_Image_Configuration;
         Configured    : Boolean;
      begin
         CuBit.Launch_Configurations.Get (Configuration, Configured);
         Valid := Configured and then Configuration.Boot_Image /= 0;
         if Valid then
            Boot_Image_Bytes := Configuration.Boot_Image;
            Cpio.init
              (Archive, toAddr (Launch_Configuration.Boot_Image_Address),
               Configuration.Boot_Image, Valid);
         end if;
      end;
      if Valid then
         Index := Cpio.findFile (Archive, "live-rw.ext2");
         if Index < Archive.count then
            Cpio.fileView (Archive, Index, Image, Image_Size, View_OK);
            if View_OK and then Image_Size > 0 and then
              Image_Size mod Ram_Device.Block_Size = 0 and then
              Image_Size <= Unsigned_64 (Natural'Last)
            then
               Heap := CuBit.Process_Calls.Grow_Heap (Image_Size);
               if Heap /= Unsigned_64'Last and then Heap /= 0 then
                  declare
                     Source : String (1 .. Natural (Image_Size))
                       with Import, Address => Image;
                     Destination : String (1 .. Natural (Image_Size))
                       with Import, Address => toAddr (Heap);
                  begin
                     Destination := Source;
                  end;
                  Ram_Device.Initialize (toAddr (Heap), Image_Size, Ready);
               end if;
            end if;
         end if;
      end if;
      --  The seed is copied: this driver never reads the boot image again.
      --  Its whole view goes back, so the seed's pages return to the kernel
      --  once devmgr releases its own view of them (boot module lifetime).
      if Ready then
         Release_Boot_View;
         debugPrint ("ramdisk: volatile block device ready" & ASCII.LF);
         Present  := True;
         State    := Ram_Device.State;
         Identity := Ram_Device.Identity;
      else
         debugPrint ("ramdisk: image initialization failed" & ASCII.LF);
      end if;
   end Probe_And_Init;

   package Driver is new CuBit.Foundation.Block_Driver
     (Slot                      => Ram_Device.Slot,
      Writes                    => CuBit.Block_Work.Any_Client_Writes,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Probe_And_Init            => Probe_And_Init,
      Post                      => Ram_Device.Post,
      Finished                  => Ram_Device.Finished,
      Collect                   => Ram_Device.Collect,
      Cancel                    => Ram_Device.Cancel,
      Note                      => Ram_Device.Note,
      Quiesce                   => Ram_Device.Quiesce);
begin
   Driver.Run (Devmgr => Startup.Ready);
end Main;
