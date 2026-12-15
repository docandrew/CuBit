--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;
with CuBit.Canonical_Readers;

--  The typed setting trust.zone.<member>: a CCL Trust_Zone (CCL.Interfaces.Trust_Zone.TYPE_SOURCE),
--  as Ada types, and Decode, which reads its canonical source
--  (CCL.Typed_Settings renders it; CuBit.Canonical_Readers).
package CCL.Setting_Codecs.Trust_Zone with SPARK_Mode, Pure is
   subtype Text is CuBit.Canonical_Readers.Text;
   type Zone_Principal_Value is (Standard_User, Machine_Owner, Admin_User, Autonomous_Agent, Ephemeral_Guest);
   type Zone_Channel_Value is range 0 .. 255;
   type Zone_RGB_Value is record
      red : Zone_Channel_Value := Zone_Channel_Value'First;
      green : Zone_Channel_Value := Zone_Channel_Value'First;
      blue : Zone_Channel_Value := Zone_Channel_Value'First;
   end record;
   type Zone_Storage_Value is record
      home : Text := CuBit.Canonical_Readers.Empty_Text;
      rw : Text := CuBit.Canonical_Readers.Empty_Text;
      ro : Text := CuBit.Canonical_Readers.Empty_Text;
      ephemeral : Boolean := False;
      sys_ro : Boolean := False;
   end record;
   type Zone_Network_Value is (None, Public_Web, Standard);
   type Zone_Connections_Value is range 0 .. 256;
   type Zone_Port_Value is range 0 .. 65535;
   type Zone_Net_Value is record
      profile : Zone_Network_Value := Zone_Network_Value'First;
      lan : Boolean := False;
      max_conn : Zone_Connections_Value := Zone_Connections_Value'First;
      listen_first : Zone_Port_Value := Zone_Port_Value'First;
      listen_last : Zone_Port_Value := Zone_Port_Value'First;
   end record;
   type Zone_Auth_Value is (None, Password, Hardware_Key, Federated_MFA);
   type Zone_Unlock_Value is record
      auth : Zone_Auth_Value := Zone_Auth_Value'First;
      presence : Boolean := False;
      confirm : Boolean := False;
   end record;
   type Zone_Budget_Value is range 0 .. 4;
   type Zone_Rank_Value is range 0 .. 3;
   type Trust_Zone_Value is record
      label : Text := CuBit.Canonical_Readers.Empty_Text;
      principal : Zone_Principal_Value := Zone_Principal_Value'First;
      template : Boolean := False;
      default : Boolean := False;
      color : Zone_RGB_Value := (others => <>);
      storage : Zone_Storage_Value := (others => <>);
      network : Zone_Net_Value := (others => <>);
      unlock : Zone_Unlock_Value := (others => <>);
      shielded : Boolean := False;
      debug : Boolean := False;
      subdomains : Zone_Budget_Value := Zone_Budget_Value'First;
      rank : Zone_Rank_Value := Zone_Rank_Value'First;
      roles : Text := CuBit.Canonical_Readers.Empty_Text;
      categories : Text := CuBit.Canonical_Readers.Empty_Text;
   end record;

   --  Item is the value when Success: Source is exactly the canonical
   --  source of a Trust_Zone. Otherwise Item is (others => <>).
   procedure Decode (Source : String; Item : out Trust_Zone_Value; Success : out Boolean)
   with Global => null, Always_Terminates;
end CCL.Setting_Codecs.Trust_Zone;

