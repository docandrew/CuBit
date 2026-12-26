------------------------------------------------------------------------------
--  CuBit Capability-Confined Camera Broker IPC Protocol
--  (camera.app / Deskbar Privacy Indicator <-> camera.svc)
--
--  Applications with explicit manifest capability (service "camera" "camera")
--  discover cameras, start/stop bounded capture sessions, and receive decoded
--  0xAARRGGBB frames via a shared Camera_Frame_Buffer memory object.
--  Applications NEVER receive raw USB, DMA, or xhci.drv access.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UVC_Types;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;

package CuBit.Camera_Protocol with
   SPARK_Mode => On,
   Pure
is
   package F  renames CuBit.Foundation;
   package AP renames CuBit.Foundation.Authority_Policy;

   Camera_Service_Role : constant := 64;
   Client_Role         : constant F.Role_ID := AP.Role_Camera_Client;
   Observer_Role       : constant F.Role_ID := AP.Role_Camera_Observer;

   --  Unforgeable endpoint authority badges from the single Foundation policy table.
   Camera_Client_Tag   : constant Unsigned_64 := Unsigned_64 (AP.Badge_Camera_Client);
   Camera_Observer_Tag : constant Unsigned_64 := Unsigned_64 (AP.Badge_Camera_Observer);

   --  Query attached camera inventory & negotiated/preferred mode.
   --  Reply:
   --    w0 = Status_Flags (Flag_Camera_Present | Flag_Streaming | Flag_Privacy_LED_On)
   --    w1 = Preferred_Width (0..15) | Preferred_Height (16..31) |
   --         Pixel_Format (32..39) | FPS (40..47) | UVC_Version (48..55)
   --    w2 = Vendor_ID (0..15) | Product_ID (16..31) | Active_Sessions (32..47)
   --    w3 = Generation
   Op_Camera_List           : constant Unsigned_32 := 16#5F01#;

   --  Start a live capture session.
   --  Carried handles:
   --    [1] Writable CAP_MEMORY Camera_Frame_Buffer (>= Camera_Frame_Buffer.Buffer_Pages)
   --    [2] Optional Notification waker (signaled when each decoded frame is published)
   --  Request:
   --    w0 = Requested_Width (0 = auto)
   --    w1 = Requested_Height (0 = auto)
   --    w2 = Requested_Format (0 = auto, or UVC_Types.Pixel_Format'Enum_Rep)
   --  Reply:
   --    w0 = Stream_ID (> 0)
   --    w1 = Active_Width (0..15) | Active_Height (16..31) |
   --         Active_Format (32..39) | Active_FPS (40..47)
   --    w2 = Generation
   Op_Camera_Start          : constant Unsigned_32 := 16#5F02#;

   --  Stop an active capture session. When the last session stops, camera.svc
   --  immediately commands xhci.drv to switch the UVC VideoStreaming interface
   --  back to Alternate Setting 0 (hardware camera LED turns OFF).
   --  Request: w0 = Stream_ID
   --  Reply:   w0 = Remaining_Sessions
   Op_Camera_Stop           : constant Unsigned_32 := 16#5F03#;

   --  Renew session lease (clients call every ~1000 ms; sessions silent for
   --  > Lease_Timeout_Ms are automatically reaped and trigger Alt-0 LED teardown).
   --  Request: w0 = Stream_ID
   --  Reply:   w0 = Status_Flags, w1 = Total_Frames
   Op_Camera_Heartbeat      : constant Unsigned_32 := 16#5F04#;

   --  Unforgeable read-only privacy indicator status for Deskbar / Desktop.
   --  Reply:
   --    w0 = Status_Flags (Flag_Camera_Present | Flag_Streaming | Flag_Privacy_LED_On)
   --    w1 = Active_Sessions
   --    w2 = Total_Frames_Published
   --    w3 = Generation
   Op_Camera_Privacy_Status : constant Unsigned_32 := 16#5F05#;

   ---------------------------------------------------------------------------
   --  Shared Typed Operation_Contract Table (FOUND-001.1)
   ---------------------------------------------------------------------------
   type Op_Kind is
     (Kind_List,
      Kind_Start,
      Kind_Stop,
      Kind_Heartbeat,
      Kind_Privacy_Status);

   type Contract_Table is array (Op_Kind) of F.Operation_Contract;

   Contract : constant Contract_Table :=
     [Kind_List =>
        (Label          => F.Operation_Label (Op_Camera_List),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Start =>
        (Label          => F.Operation_Label (Op_Camera_Start),
         Required_Auth  => F.Auth_Client,
         Loan           => F.Read_Write,
         Min_Loan_Bytes => F.Page_Bytes,
         Wipe_Loan      => False),
      Kind_Stop =>
        (Label          => F.Operation_Label (Op_Camera_Stop),
         Required_Auth  => F.Auth_Client,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Heartbeat =>
        (Label          => F.Operation_Label (Op_Camera_Heartbeat),
         Required_Auth  => F.Auth_Client,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Privacy_Status =>
        (Label          => F.Operation_Label (Op_Camera_Privacy_Status),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False)];

   function Authorized_For_Op
     (Raw_Tag : Unsigned_64;
      Op      : Op_Kind) return Boolean is
     (AP.Raw_Badge_Satisfies (Raw_Tag, AP.Provider_Camera, Contract (Op).Required_Auth));

   Reply_OK  : constant Unsigned_32 := 16#F000#;
   Reply_Err : constant Unsigned_32 := 16#F001#;

   Flag_Camera_Present : constant Unsigned_64 := 2 ** 0;
   Flag_Streaming      : constant Unsigned_64 := 2 ** 1;
   Flag_Privacy_LED_On : constant Unsigned_64 := 2 ** 2;

   Lease_Timeout_Ms : constant Unsigned_64 := 3_000;

   Err_No_Camera     : constant Unsigned_64 := 1;
   Err_Bad_Buffer    : constant Unsigned_64 := 2;
   Err_Too_Many      : constant Unsigned_64 := 3;
   Err_Bad_Session   : constant Unsigned_64 := 4;
   Err_Hardware_Fail : constant Unsigned_64 := 5;
   Err_Unsupported   : constant Unsigned_64 := 6;
   Err_Unauthorized  : constant Unsigned_64 := 7;

   function Pack_Mode_Word
     (Width   : UVC_Types.Frame_Width;
      Height  : UVC_Types.Frame_Height;
      Format  : UVC_Types.Pixel_Format;
      FPS     : Natural;
      Version : UVC_Types.UVC_Version := UVC_Types.UVC_1_1) return Unsigned_64
   is
     (Unsigned_64 (Width)
      or Shift_Left (Unsigned_64 (Height), 16)
      or Shift_Left (Unsigned_64 (UVC_Types.Pixel_Format'Enum_Rep (Format)), 32)
      or Shift_Left (Unsigned_64 (Natural'Min (255, FPS)), 40)
      or Shift_Left (Unsigned_64 (UVC_Types.UVC_Version'Enum_Rep (Version)), 48));

   function Mode_Width (Word : Unsigned_64) return UVC_Types.Frame_Width is
     (UVC_Types.Frame_Width (Unsigned_64'Min (Unsigned_64 (UVC_Types.Frame_Width'Last), Word and 16#FFFF#)));

   function Mode_Height (Word : Unsigned_64) return UVC_Types.Frame_Height is
     (UVC_Types.Frame_Height
        (Unsigned_64'Min (Unsigned_64 (UVC_Types.Frame_Height'Last), Shift_Right (Word, 16) and 16#FFFF#)));

   function Mode_Format (Word : Unsigned_64) return UVC_Types.Pixel_Format is
     (case (Shift_Right (Word, 32) and 16#FF#) is
         when 1      => UVC_Types.Format_YUY2,
         when 2      => UVC_Types.Format_NV12,
         when 3      => UVC_Types.Format_MJPEG,
         when others => UVC_Types.Format_Unknown);

   function Mode_FPS (Word : Unsigned_64) return Natural is
     (Natural (Shift_Right (Word, 40) and 16#FF#));

   function Mode_Version (Word : Unsigned_64) return UVC_Types.UVC_Version is
     (case (Shift_Right (Word, 48) and 16#FF#) is
         when 1      => UVC_Types.UVC_1_0,
         when 2      => UVC_Types.UVC_1_1,
         when 3      => UVC_Types.UVC_1_5,
         when others => UVC_Types.UVC_Unknown);

end CuBit.Camera_Protocol;
