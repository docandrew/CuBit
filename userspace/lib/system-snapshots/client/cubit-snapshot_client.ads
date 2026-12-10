------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Thin IPC client for snapshots.svc (CuBit.Snapshot_Protocol).
--  Used by ccl-console.app (lightweight REPL) and Desktop Settings (3D System
--  Snapshots UI) so neither client needs Storehouse, toolchain, or vault
--  filesystem scopes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Snapshot_Protocol;

package CuBit.Snapshot_Client is
   package SP renames CuBit.Snapshot_Protocol;

   procedure Bind
     (Observer : CuBit.Handles.Endpoint;
      Control  : CuBit.Handles.Endpoint);

   function Has_Observer return Boolean;
   function Has_Control  return Boolean;

   procedure Status
     (Current         : out Unsigned_64;
      Latest          : out Unsigned_64;
      Try_Active      : out Boolean;
      Try_Remaining_S : out Unsigned_64;
      OK              : out Boolean);

   procedure List
     (Text    : out String;
      Length  : out Natural;
      Current : out Unsigned_64;
      OK      : out Boolean);

   procedure Show
     (Number : Unsigned_64;
      Text   : out String;
      Length : out Natural;
      OK     : out Boolean);

   procedure Diff
     (From_N, To_N : Unsigned_64;
      Text         : out String;
      Length       : out Natural;
      OK           : out Boolean);

   procedure Export_Declarative
     (Number : Unsigned_64;
      Text   : out String;
      Length : out Natural;
      OK     : out Boolean);

   procedure Record_Snapshot
     (Label      : String;
      New_Number : out Unsigned_64;
      OK         : out Boolean);

   procedure Switch_To
     (Target      : Unsigned_64;
      Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean);

   procedure Rollback
     (Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean);

   procedure Revert_Service
     (Service     : String;
      Target      : Unsigned_64;
      Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean);

   procedure Toggle_Star
     (Number      : Unsigned_64;
      New_Starred : out Boolean;
      OK          : out Boolean);

   procedure Confirm_Try
     (Current : out Unsigned_64;
      OK      : out Boolean);

   procedure Build_Component
     (Rel_Path   : String;
      Exit_Code  : out Unsigned_64;
      Summary    : out String;
      Sum_Length : out Natural;
      OK         : out Boolean);

   procedure Start_Build
     (Rel_Path : String;
      Build_ID : out Unsigned_64;
      OK       : out Boolean);

   procedure Poll_Build
     (Build_ID     : Unsigned_64;
      State        : out Unsigned_64;
      Exit_Code    : out Unsigned_64;
      Chunk        : out String;
      Chunk_Length : out Natural;
      OK           : out Boolean);

   procedure Activate_Digest
     (Service     : String;
      Hex_Digest  : String;
      Try_Seconds : Unsigned_64;
      Label       : String;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean);

   procedure GC_Storehouse
     (Keep_Recent : Unsigned_64;
      Removed     : out Unsigned_64;
      Kept        : out Unsigned_64;
      OK          : out Boolean);

   procedure Run_Digest
     (Hex_Digest : String;
      Exit_Code  : out Unsigned_64;
      Summary    : out String;
      Sum_Length : out Natural;
      OK         : out Boolean);

end CuBit.Snapshot_Client;
