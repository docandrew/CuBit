pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Block_Script;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Ring_Channel;
with CuBit.Block_Ring_Layout;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Handles;
with CuBit.Messages; use CuBit.Messages;
with Ram_Device;
with Ring_Fixture;

package body Ring_Harness is

   package BRL     renames CuBit.Block_Ring_Layout;
   package Ring_Ch renames CuBit.Block_Ring_Channel;
   use type Ring_Ch.Token;

   Owner : constant Process_ID := From_Word (42);

   Disk_Base  : System.Address := System.Null_Address;
   Disk_Bytes : Natural := 0;
   Step       : Natural := 0;
   Client_Ch  : Ring_Ch.Client;

   procedure Probe_Ram
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out Device_State;
      Identity  : out CuBit.Device_Identities.Identity)
   is
   begin
      Present := True;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      State := Ram_Device.State;
      Identity := Ram_Device.Identity;
   end Probe_Ram;

   package Ring_Driver is new CuBit.Foundation.Block_Driver
     (Slot                      => Ram_Device.Slot,
      Writes                    => Any_Client_Writes,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Readiness                 => CuBit.Foundation.Lifecycle.No_Ready_Endpoint,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Probe_And_Init            => Probe_Ram,
      Post                      => Ram_Device.Post,
      Finished                  => Ram_Device.Finished,
      Collect                   => Ram_Device.Collect,
      Cancel                    => Ram_Device.Cancel,
      Note                      => Ram_Device.Note,
      Quiesce                   => Ram_Device.Quiesce);

   procedure On_Idle is
      Submitted : Boolean;
      Ring_Peer : Boolean;
      Got       : Boolean;
      Comp      : Ring_Ch.Queues.Completion;
   begin
      Step := Step + 1;
      case Step is
         when 1 =>
            pragma Assert (Ring_Fixture.Accept_Count = 1);
            pragma Assert (Ring_Fixture.Reply_Count = 1);
            pragma Assert (Ring_Fixture.Last_Arena_Bytes = 4096);
            pragma Assert (Block_Script.Last.Response.tag.label = REPLY_OK);
            pragma Assert (Block_Script.Last.Response.words (0) = 4096);

            Ring_Ch.Attach_Client
              (Client_Ch,
               Own_Region    => Ring_Fixture.Client_Region'Address,
               Server_Region => Ring_Fixture.Server_Region'Address);

            declare
               Write_Slice : String (1 .. 1024)
                 with Import,
                      Address => Ring_Fixture.Client_Region'Address
                                 + BRL.Client_Arena_Offset + 512;
            begin
               Write_Slice := [others => 'R'];
            end;

            Ring_Ch.Submit
              (Client_Ch,
               Tag       => 101,
               Item      => (First_Block  => 4,
                             Block_Count  => 2,
                             Arena_Offset => 512,
                             Opcode       => BRL.Op_Write,
                             Flags        => BRL.Flag_None,
                             Reserved     => 0),
               Submitted => Submitted,
               Ring_Peer => Ring_Peer);
            pragma Assert (Submitted and then Ring_Peer);

         when 2 =>
            Ring_Ch.Reap (Client_Ch, Comp, Got);
            pragma Assert (Got and then Comp.Tag = 101);
            pragma Assert (Comp.Answer.Status = BRL.Status_OK);
            pragma Assert (Comp.Answer.Moved = 1024);

            declare
               Disk_View : String (1 .. Disk_Bytes)
                 with Import, Address => Disk_Base;
            begin
               pragma Assert (Disk_View (2048) = 'M');
               pragma Assert (Disk_View (2049 .. 3072) = [2049 .. 3072 => 'R']);
               pragma Assert (Disk_View (3073) = 'M');
            end;

            Ring_Ch.Submit
              (Client_Ch,
               Tag       => 102,
               Item      => (First_Block  => 4,
                             Block_Count  => 2,
                             Arena_Offset => 1024,
                             Opcode       => BRL.Op_Read,
                             Flags        => BRL.Flag_None,
                             Reserved     => 0),
               Submitted => Submitted,
               Ring_Peer => Ring_Peer);
            pragma Assert (Submitted and then Ring_Peer);

         when 3 =>
            Ring_Ch.Reap (Client_Ch, Comp, Got);
            pragma Assert (Got and then Comp.Tag = 102);
            pragma Assert (Comp.Answer.Status = BRL.Status_OK);
            pragma Assert (Comp.Answer.Moved = 1024);

            declare
               Read_Slice : String (1 .. 1024)
                 with Import,
                      Address => Ring_Fixture.Server_Region'Address
                                 + BRL.Server_Arena_Offset + 1024;
            begin
               pragma Assert (Read_Slice = [1 .. 1024 => 'R']);
            end;

            Ring_Ch.Submit
              (Client_Ch,
               Tag       => 103,
               Item      => (First_Block  => 0,
                             Block_Count  => 0,
                             Arena_Offset => 0,
                             Opcode       => BRL.Op_Flush,
                             Flags        => BRL.Flag_None,
                             Reserved     => 0),
               Submitted => Submitted,
               Ring_Peer => Ring_Peer);
            pragma Assert (Submitted);

            Ring_Ch.Submit
              (Client_Ch,
               Tag       => 104,
               Item      => (First_Block  => 15,
                             Block_Count  => 2,
                             Arena_Offset => 0,
                             Opcode       => BRL.Op_Read,
                             Flags        => BRL.Flag_None,
                             Reserved     => 0),
               Submitted => Submitted,
               Ring_Peer => Ring_Peer);
            pragma Assert (Submitted);

            Ring_Ch.Submit
              (Client_Ch,
               Tag       => 105,
               Item      => (First_Block  => 0,
                             Block_Count  => 2,
                             Arena_Offset => 3584,
                             Opcode       => BRL.Op_Write,
                             Flags        => BRL.Flag_None,
                             Reserved     => 0),
               Submitted => Submitted,
               Ring_Peer => Ring_Peer);
            pragma Assert (Submitted);

         when 4 =>
            for Expected_Tag in Ring_Ch.Token range 103 .. 105 loop
               Ring_Ch.Reap (Client_Ch, Comp, Got);
               pragma Assert (Got and then Comp.Tag = Expected_Tag);
               pragma Assert (Comp.Answer.Status = BRL.Status_Error);
               pragma Assert (Comp.Answer.Moved = 0);
            end loop;

            Block_Script.Push
              ((tag          => (label => OP_CLOSE_RING, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words        => [others => 0],
                senderDomain => <>),
               Sender => Owner);

         when 5 =>
            pragma Assert (Ring_Fixture.Close_Count = 1);
            pragma Assert (Block_Script.Last.Response.tag.label = REPLY_OK);
            Ring_Ch.Detach_Client (Client_Ch);

            Block_Script.Push
              ((tag          => (label => OP_OPEN_RING, length => 4,
                                 protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words        => [1, 0, 0, 0],
                senderDomain => <>),
               Sender => Owner);
            Block_Script.Stop_When_Idle := True;

         when 6 =>
            pragma Assert (Ring_Fixture.Accept_Count = 2);
            pragma Assert (Ring_Fixture.Reply_Count = 2);

         when others =>
            null;
      end case;
   end On_Idle;

   procedure Run_Tests (Disk : in out String) is
   begin
      Disk_Base := Disk'Address;
      Disk_Bytes := Disk'Length;
      Step := 0;
      Ring_Fixture.Reset;
      Ring_Fixture.On_Idle := On_Idle'Access;
      Block_Script.Stop_When_Idle := False;

      Block_Script.Push
        ((tag          => (label => OP_OPEN_RING, length => 4,
                           protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [1, 0, 0, 0],
          senderDomain => <>),
         Sender => Owner);

      Ring_Driver.Run;

      pragma Assert (Step >= 6);
      pragma Assert (Ring_Fixture.Close_Count = 2);
      pragma Assert (Ram_Device.State.Presence = Faulted);
      Put_Line ("RAM-RING-CHECK: PASS (open/write/read/reject/close/quiesce)");
   end Run_Tests;

end Ring_Harness;
