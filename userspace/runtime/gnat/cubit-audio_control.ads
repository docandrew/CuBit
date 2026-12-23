with Interfaces; use Interfaces;
with CuBit.Handles;

--  Distinct bearer authority, never inferred from playback access or PID.
package CuBit.Audio_Control is
   Service_Role : constant Unsigned_64 := 20;
   Authority_Tag : constant Unsigned_64 := 16#8000_0000_0000_0001#;
   --  Kernel-stamped playback/inlet role badge minted by procmgr on the
   --  standard `mixer` (role 9) capability so mixer.svc never accepts
   --  unbadged (authorityTag = 0) CCL.IPC or splice control calls, and
   --  never admits DIRECTION_INPUT microphone capture on a playback handle.
   Playback_Authority_Tag : constant Unsigned_64 := 16#4D49_5845_5200_0001#;
   --  Distinct microphone / audio capture capability (role 66, tier admin).
   --  Minted by procmgr ONLY for signed manifests declaring `audio-capture`.
   Capture_Service_Role   : constant Unsigned_64 := 66;
   Capture_Authority_Tag  : constant Unsigned_64 := 16#4D49_5845_5200_0002#;
   Get_State  : constant Unsigned_32 := 16#0507#;
   Set_State  : constant Unsigned_32 := 16#0508#;
   Set_Output : constant Unsigned_32 := 16#050A#;

   subtype Percent is Natural range 0 .. 100;

   --  Hardware output backend selected for mixer.svc playback.
   type Output_Device is (Output_None, Output_HDA, Output_USB, Output_Bluetooth);
   for Output_Device use
     (Output_None      => 0,
      Output_HDA       => 1,
      Output_USB       => 2,
      Output_Bluetooth => 3);

   Output_Mask           : constant Unsigned_64 := 16#0003#;
   Output_Flag_HDA       : constant Unsigned_64 := 2 ** 8;
   Output_Flag_USB       : constant Unsigned_64 := 2 ** 9;
   Output_Flag_Bluetooth : constant Unsigned_64 := 2 ** 10;
   Output_Flag_Capture   : constant Unsigned_64 := 2 ** 16;

   function Pack_Output_Word
     (Active         : Output_Device;
      Has_HDA        : Boolean;
      Has_USB        : Boolean;
      Has_Bluetooth  : Boolean := False;
      Capture_Active : Boolean := False) return Unsigned_64 is
     (Unsigned_64 (Output_Device'Enum_Rep (Active))
      or (if Has_HDA then Output_Flag_HDA else 0)
      or (if Has_USB then Output_Flag_USB else 0)
      or (if Has_Bluetooth then Output_Flag_Bluetooth else 0)
      or (if Capture_Active then Output_Flag_Capture else 0));

   function Valid_Output_Word (Word : Unsigned_64) return Boolean is
     ((Word and not (Output_Mask or Output_Flag_HDA or Output_Flag_USB
                     or Output_Flag_Bluetooth or Output_Flag_Capture)) = 0
      and then (Word and Output_Mask) <= Output_Device'Enum_Rep (Output_Device'Last));

   function Active_Of (Word : Unsigned_64) return Output_Device is
     (case Word and Output_Mask is
         when 1 => Output_HDA,
         when 2 => Output_USB,
         when 3 => Output_Bluetooth,
         when others => Output_None);

   function Has_HDA_Of (Word : Unsigned_64) return Boolean is
     ((Word and Output_Flag_HDA) /= 0);

   function Has_USB_Of (Word : Unsigned_64) return Boolean is
     ((Word and Output_Flag_USB) /= 0);

   function Has_Bluetooth_Of (Word : Unsigned_64) return Boolean is
     ((Word and Output_Flag_Bluetooth) /= 0);

   function Capture_Active_Of (Word : Unsigned_64) return Boolean is
     ((Word and Output_Flag_Capture) /= 0);

   type State is record
      Level          : Percent := 100;
      Muted          : Boolean := False;
      Available      : Boolean := False;
      Active         : Output_Device := Output_None;
      Has_HDA        : Boolean := False;
      Has_USB        : Boolean := False;
      Has_Bluetooth  : Boolean := False;
      Capture_Active : Boolean := False;
   end record;

   --  Service: the master-audio control endpoint (the program's startup
   --  handle for the role).
   procedure Read (Service : CuBit.Handles.Endpoint; Value : out State; Success : out Boolean);
   procedure Set (Service : CuBit.Handles.Endpoint; Level : Percent; Muted : Boolean;
                  Value : out State; Success : out Boolean);
   procedure Select_Output (Service : CuBit.Handles.Endpoint; Target : Output_Device;
                            Value : out State; Success : out Boolean);
end CuBit.Audio_Control;
