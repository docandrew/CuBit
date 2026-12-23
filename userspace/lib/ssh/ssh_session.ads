------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Transport-independent, multiplexed SSH-2 client session state machine.
--
--  @description
--  Drives the full SSH-2 lifecycle (banner, crypto-agile FIPS/PQC KEX, host
--  key verification, NEWKEYS, AES-GCM transport, userauth via password or
--  Ed25519/PIV public key, and up to 32 concurrent multiplexed channels for
--  interactive PTY shells, exec/tmux -CC, SFTP v3, and direct-tcpip tunnels)
--  via byte-oriented Feed_RX / Take_TX queues so the exact same code runs on
--  both CuBit netstack.svc streams and Linux-hosted interop tests.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SSH_Wire; use SSH_Wire;
with SSH_KEX;

package SSH_Session is

   Client_Banner : constant String := "SSH-2.0-CuBitSSH_1.0";

   Max_Channels        : constant := 32;
   Max_Username_Bytes  : constant := 128;
   Max_Password_Bytes  : constant := 256;
   Max_Command_Bytes   : constant := 512;
   Initial_Window      : constant Unsigned_32 := 2 * 1024 * 1024;
   Max_Channel_Packet  : constant Unsigned_32 := 32_768;
   IO_Buffer_Bytes     : constant N32 := 131_072;

   subtype Channel_Slot is Natural range 0 .. Max_Channels - 1;
   subtype Channel_Ref  is Integer range -1 .. Max_Channels - 1;
   No_Channel : constant Channel_Ref := -1;

   type Session_Phase is
     (Phase_Init,
      Phase_Wait_Banner,
      Phase_Wait_KEXINIT,
      Phase_Wait_KEX_Reply,
      Phase_Wait_Host_Key,
      Phase_Wait_NEWKEYS,
      Phase_Wait_Service_Accept,
      Phase_Wait_Auth_Choice,
      Phase_Wait_SK_Sign,
      Phase_Wait_External_Sign,
      Phase_Wait_Userauth,
      Phase_Ready,
      Phase_Closed,
      Phase_Error);

   type Auth_Kind is
     (Auth_Interactive,
      Auth_Password,
      Auth_Ed25519_Key,
      Auth_FIDO2_Ed25519,
      Auth_External_Ed25519);

   type Channel_Kind is
     (Chan_Free,
      Chan_Shell,
      Chan_Exec,
      Chan_Exec_Raw,
      Chan_SFTP,
      Chan_Direct_TCPIP);

   type Channel_Phase is
     (Ch_Closed,
      Ch_Opening,
      Ch_Requesting_PTY,
      Ch_Starting_Subsys,
      Ch_Open);

   type Channel_Record is record
      Kind           : Channel_Kind  := Chan_Free;
      Phase          : Channel_Phase := Ch_Closed;
      Local_ID       : Unsigned_32   := 0;
      Remote_ID      : Unsigned_32   := 0;
      Local_Window   : Unsigned_32   := 0;
      Remote_Window  : Unsigned_32   := 0;
      Remote_Max_Pkt : Unsigned_32   := Max_Channel_Packet;
      PTY_Cols       : Positive      := 80;
      PTY_Rows       : Positive      := 24;
      Command        : String (1 .. Max_Command_Bytes) := [others => ' '];
      Command_Len    : Natural range 0 .. Max_Command_Bytes := 0;
      EOF_Received   : Boolean       := False;
      Exit_Status    : Integer       := -1;
   end record;

   type Event_Kind is
     (Evt_None,
      Evt_Connected,
      Evt_Need_Host_Key,
      Evt_Need_Auth,
      Evt_Need_SK_Sign,
      Evt_Need_External_Sign,
      Evt_Auth_Failed,
      Evt_Error,
      Evt_Channel_Open,
      Evt_Channel_Data,
      Evt_Channel_EOF,
      Evt_Channel_Close);

   type Event is record
      Kind        : Event_Kind  := Evt_None;
      Channel     : Channel_Ref := No_Channel;
      Data_Len    : N32         := 0;
      Exit_Status : Integer     := -1;
   end record;

   type Byte_Buf_Access is access Byte_Seq (0 .. IO_Buffer_Bytes - 1);
   type Channel_Array is array (Channel_Slot) of Channel_Record;

   Max_Known_Hosts : constant := 32;
   type Known_Host_Entry is record
      Host     : String (1 .. 255) := [others => ' '];
      Host_Len : Natural range 0 .. 255 := 0;
      FP       : Bytes_32 := [others => 0];
   end record;
   type Known_Host_Array is array (1 .. Max_Known_Hosts) of Known_Host_Entry;

   type Session is limited record
      Phase          : Session_Phase := Phase_Init;
      Error_Detail   : String (1 .. 128) := [others => ' '];
      Error_Len      : Natural range 0 .. 128 := 0;

      Server_Banner  : String (1 .. 255) := [others => ' '];
      Server_Ban_Len : Natural range 0 .. 255 := 0;

      Client_KEXINIT : Byte_Seq (0 .. 1023) := [others => 0];
      Client_KEX_Len : N32 := 0;
      Server_KEXINIT : Byte_Seq (0 .. 4095) := [others => 0];
      Server_KEX_Len : N32 := 0;

      Negotiated     : Negotiated_Algorithms;
      KEX            : SSH_KEX.Ephemeral_State;
      Session_ID     : Byte_Seq (0 .. SSH_KEX.Max_Hash_Bytes - 1) := [others => 0];
      Session_ID_Len : N32 := 0;
      Host_Key_FP    : Bytes_32 := [others => 0];
      Host_Key_Trusted : Boolean := False;
      Host_Name      : String (1 .. 255) := [others => ' '];
      Host_Name_Len  : Natural range 0 .. 255 := 0;
      Known_Hosts    : Known_Host_Array;
      Known_Host_Count : Natural range 0 .. Max_Known_Hosts := 0;
      Pending_Keys   : SSH_KEX.Session_Keys;
      Has_Pending_K  : Boolean := False;

      C2S_Cipher     : Cipher_State;
      S2C_Cipher     : Cipher_State;

      --  Auth credentials (wiped immediately once Phase_Ready or Phase_Error!)
      Username       : String (1 .. Max_Username_Bytes) := [others => ' '];
      Username_Len   : Natural range 0 .. Max_Username_Bytes := 0;
      Auth_Mode      : Auth_Kind := Auth_Password;
      Password       : String (1 .. Max_Password_Bytes) := [others => ' '];
      Password_Len   : Natural range 0 .. Max_Password_Bytes := 0;
      Ed25519_PK     : Bytes_32 := [others => 0];
      Ed25519_SK     : Bytes_64 := [others => 0];
      --  FIDO2 hardware security key (sk-ssh-ed25519@openssh.com) state:
      SK_App         : String (1 .. 64) := [1 => 's', 2 => 's', 3 => 'h', 4 => ':', others => ' '];
      SK_App_Len     : Natural range 0 .. 64 := 4;
      SK_Challenge   : Bytes_32 := [others => 0];
      --  External Login Helper (ssh-sign.app) RFC 4252 To_Sign payload:
      External_To_Sign     : Byte_Seq (0 .. 1023) := [others => 0];
      External_To_Sign_Len : N32 := 0;
      --  Server's "authentications that can continue" list on USERAUTH_FAILURE:
      Interactive_Auth : Boolean := False;
      Auth_Methods     : String (1 .. 128) := [others => ' '];
      Auth_Meth_Len    : Natural range 0 .. 128 := 0;

      --  Multiplexed channels (up to 32 concurrent over ONE SSH connection)
      Channels       : Channel_Array;

      --  Heap-allocated streaming RX/TX buffers
      RX_Buf         : Byte_Buf_Access := null;
      RX_Len         : N32 := 0;
      TX_Buf         : Byte_Buf_Access := null;
      TX_Len         : N32 := 0;

      --  Last packet payload scratch (heap-allocated)
      Pkt_Buf        : Byte_Buf_Access := null;
      Event_Data     : Byte_Buf_Access := null;
   end record;

   --  Interactive post-handshake authentication: completes KEX and sends an
   --  RFC 4252 "none" probe so Poll_Event yields Evt_Need_Auth with the
   --  server's exact accepted methods (Server_Auth_Methods / Server_Accepts_Method).
   --  Caller then responds with Submit_Password or Submit_FIDO2_Ed25519.
   procedure Initialize_Interactive
     (S        : in out Session;
      Username : in     String);

   procedure Submit_Password
     (S        : in out Session;
      Password : in     String);

   procedure Submit_FIDO2_Ed25519
     (S           : in out Session;
      PK          : in     Bytes_32;
      Application : in     String := "ssh:");

   --  Zero-exposure vault-backed Ed25519 authentication via ssh-sign.app
   --  (com.cubit-os.login-helper.ssh@1): caller holds ONLY the 32-byte public
   --  key. Once KEX + ssh-userauth complete, Poll_Event yields
   --  Evt_Need_External_Sign; caller forwards Copy_External_To_Sign to
   --  ssh-sign.app and delivers the 64-byte signature via
   --  Complete_External_Ed25519_Sign.
   procedure Initialize_External_Ed25519
     (S        : in out Session;
      Username : in     String;
      PK       : in     Bytes_32);

   procedure Submit_External_Ed25519
     (S        : in out Session;
      PK       : in     Bytes_32);

   function External_To_Sign_Length (S : Session) return N32 is
     (S.External_To_Sign_Len);

   procedure Copy_External_To_Sign
     (S       : in  Session;
      Out_Buf : out Byte_Seq;
      Out_Len : out N32);

   procedure Complete_External_Ed25519_Sign
     (S   : in out Session;
      Sig : in     Bytes_64);

   procedure Initialize_Password
     (S        : in out Session;
      Username : in     String;
      Password : in     String);

   procedure Initialize_Ed25519
     (S        : in out Session;
      Username : in     String;
      PK       : in     Bytes_32;
      SK       : in     Bytes_64);

   --  Hardware-backed FIDO2 resident/non-resident key authentication
   --  (`sk-ssh-ed25519@openssh.com`, OpenSSH PROTOCOL.u2f). Once KEX and
   --  ssh-userauth service accept complete, Poll_Event yields Evt_Need_SK_Sign
   --  with SK_Challenge(S) = SHA256(RFC 4252 To_Sign). The caller asks
   --  hwkey.svc / SPARKFIDO2 to sign and delivers the result via
   --  Complete_FIDO2_Sign.
   procedure Initialize_FIDO2_Ed25519
     (S           : in out Session;
      Username    : in     String;
      PK          : in     Bytes_32;
      Application : in     String := "ssh:");

   procedure Complete_FIDO2_Sign
     (S       : in out Session;
      Sig     : in     Bytes_64;
      Flags   : in     Byte;
      Counter : in     Unsigned_32);

   function SK_Challenge_Hash (S : Session) return Bytes_32 is (S.SK_Challenge);
   function SK_Application (S : Session) return String is
     (S.SK_App (1 .. S.SK_App_Len));
   function Server_Auth_Methods (S : Session) return String is
     (S.Auth_Methods (1 .. S.Auth_Meth_Len));
   function Server_Accepts_Method (S : Session; Method : String) return Boolean;

   --  Host-key pinning: set the target host name for this connection and
   --  load persistent known_hosts pins (host name -> SHA-256 host-key FP).
   --  An unknown host pauses in Phase_Wait_Host_Key and raises
   --  Evt_Need_Host_Key; Complete_Host_Key_Approval records/accepts it or
   --  rejects it. A pinned host with a different key fails closed.
   procedure Set_Host_Name (S : in out Session; Host : String);
   procedure Add_Known_Host (S : in out Session; Host : String; FP : Bytes_32);
   procedure Complete_Host_Key_Approval (S : in out Session; Approved : Boolean);
   function Current_Host_Name (S : Session) return String;
   function Host_Key_Authenticated (S : Session) return Boolean is
     (S.Phase /= Phase_Wait_Host_Key and then S.Phase /= Phase_Error
      and then S.Host_Key_Trusted);

   --  Start banner + KEXINIT handshake (queues initial bytes into TX_Buf).
   procedure Start (S : in out Session);

   --  Feed newly received TCP bytes from the socket into the SSH state machine.
   procedure Feed_RX (S : in out Session; Data : Byte_Seq; Accepted : out N32);

   --  Pop pending outbound ciphertext bytes to write to the TCP socket.
   procedure Take_TX (S : in out Session; Out_Buf : out Byte_Seq; Taken : out N32);
   function Has_TX (S : Session) return Boolean is (S.TX_Len > 0);

   --  Advance the state machine by one packet/event.
   --  When E.Kind = Evt_Channel_Data, bytes live in S.Event_Data (0 .. E.Data_Len - 1).
   procedure Poll_Event (S : in out Session; E : out Event);

   --  Multiplexed channel operations (callable once Phase = Phase_Ready):
   procedure Open_Shell
     (S       : in out Session;
      Cols    : in     Positive;
      Rows    : in     Positive;
      Channel : out    Channel_Ref);

   --  Open a PTY channel running a specific command (e.g. "tmux -CC new-session -A -s cussh"
   --  or "cd /path && exec $SHELL -l").
   procedure Open_Exec_PTY
     (S       : in out Session;
      Command : in     String;
      Cols    : in     Positive;
      Rows    : in     Positive;
      Channel : out    Channel_Ref);

   --  Open a non-PTY exec channel (for `git-upload-pack`, `git-receive-pack`,
   --  and clean binary/script pipes without PTY line-discipline mangling).
   procedure Open_Exec_Raw
     (S       : in out Session;
      Command : in     String;
      Channel : out    Channel_Ref);

   --  Open a sibling SFTP v3 subsystem channel on the exact same SSH connection!
   procedure Open_SFTP
     (S       : in out Session;
      Channel : out    Channel_Ref);

   --  Open a direct-tcpip port forward channel (-L / ProxyJump).
   procedure Open_Direct_TCPIP
     (S           : in out Session;
      Target_Host : in     String;
      Target_Port : in     Unsigned_16;
      Channel     : out    Channel_Ref);

   procedure Send_Channel_Data
     (S       : in out Session;
      Channel : in     Channel_Slot;
      Data    : in     Byte_Seq;
      OK      : out    Boolean);

   procedure Resize_PTY
     (S       : in out Session;
      Channel : in     Channel_Slot;
      Cols    : in     Positive;
      Rows    : in     Positive);

   procedure Send_Channel_EOF
     (S       : in out Session;
      Channel : in     Channel_Slot);

   procedure Close_Channel
     (S       : in out Session;
      Channel : in     Channel_Slot);

   --  Zeroize all keys, credentials, and cipher contexts.
   procedure Shutdown (S : in out Session);

   function Error_Text (S : Session) return String is
     (S.Error_Detail (1 .. S.Error_Len));

end SSH_Session;
