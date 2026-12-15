--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;
with Interfaces;

package body CCL.Setting_Codecs.Trust_Zone with SPARK_Mode is
   package R renames CuBit.Canonical_Readers;

   procedure Read_Zone_Principal
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Principal_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      Item := Zone_Principal_Value'First;
      if not OK then
         return;
      elsif R.Next_Is_Word (Source, Position, "Zone_Principal.Standard_User") then
         R.Expect_Word (Source, Position, OK, "Zone_Principal.Standard_User");
         Item := Standard_User;
      elsif R.Next_Is_Word (Source, Position, "Zone_Principal.Machine_Owner") then
         R.Expect_Word (Source, Position, OK, "Zone_Principal.Machine_Owner");
         Item := Machine_Owner;
      elsif R.Next_Is_Word (Source, Position, "Zone_Principal.Admin_User") then
         R.Expect_Word (Source, Position, OK, "Zone_Principal.Admin_User");
         Item := Admin_User;
      elsif R.Next_Is_Word (Source, Position, "Zone_Principal.Autonomous_Agent") then
         R.Expect_Word (Source, Position, OK, "Zone_Principal.Autonomous_Agent");
         Item := Autonomous_Agent;
      elsif R.Next_Is_Word (Source, Position, "Zone_Principal.Ephemeral_Guest") then
         R.Expect_Word (Source, Position, OK, "Zone_Principal.Ephemeral_Guest");
         Item := Ephemeral_Guest;
      else
         OK := False;
      end if;
   end Read_Zone_Principal;

   procedure Read_Zone_Channel
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Channel_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
      Value : Interfaces.Integer_64;
   begin
      R.Read_Integer (Source, Position, OK, Interfaces.Integer_64 (Zone_Channel_Value'First), Interfaces.Integer_64 (Zone_Channel_Value'Last), Value);
      Item := Zone_Channel_Value (Value);
   end Read_Zone_Channel;

   procedure Read_Zone_RGB
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_RGB_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Zone_RGB");
      R.Expect (Source, Position, OK, " red => ");
      Read_Zone_Channel (Source, Position, OK, Item.red);
      R.Expect (Source, Position, OK, " green => ");
      Read_Zone_Channel (Source, Position, OK, Item.green);
      R.Expect (Source, Position, OK, " blue => ");
      Read_Zone_Channel (Source, Position, OK, Item.blue);
      R.Expect (Source, Position, OK, ")");
   end Read_Zone_RGB;

   procedure Read_Zone_Storage
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Storage_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Zone_Storage");
      R.Expect (Source, Position, OK, " home => ");
      R.Read_Text (Source, Position, OK, Item.home);
      R.Expect (Source, Position, OK, " rw => ");
      R.Read_Text (Source, Position, OK, Item.rw);
      R.Expect (Source, Position, OK, " ro => ");
      R.Read_Text (Source, Position, OK, Item.ro);
      R.Expect (Source, Position, OK, " ephemeral => ");
      R.Read_Boolean (Source, Position, OK, Item.ephemeral);
      R.Expect (Source, Position, OK, " sys_ro => ");
      R.Read_Boolean (Source, Position, OK, Item.sys_ro);
      R.Expect (Source, Position, OK, ")");
   end Read_Zone_Storage;

   procedure Read_Zone_Network
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Network_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      Item := Zone_Network_Value'First;
      if not OK then
         return;
      elsif R.Next_Is_Word (Source, Position, "Zone_Network.None") then
         R.Expect_Word (Source, Position, OK, "Zone_Network.None");
         Item := None;
      elsif R.Next_Is_Word (Source, Position, "Zone_Network.Public_Web") then
         R.Expect_Word (Source, Position, OK, "Zone_Network.Public_Web");
         Item := Public_Web;
      elsif R.Next_Is_Word (Source, Position, "Zone_Network.Standard") then
         R.Expect_Word (Source, Position, OK, "Zone_Network.Standard");
         Item := Standard;
      else
         OK := False;
      end if;
   end Read_Zone_Network;

   procedure Read_Zone_Connections
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Connections_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
      Value : Interfaces.Integer_64;
   begin
      R.Read_Integer (Source, Position, OK, Interfaces.Integer_64 (Zone_Connections_Value'First), Interfaces.Integer_64 (Zone_Connections_Value'Last), Value);
      Item := Zone_Connections_Value (Value);
   end Read_Zone_Connections;

   procedure Read_Zone_Port
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Port_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
      Value : Interfaces.Integer_64;
   begin
      R.Read_Integer (Source, Position, OK, Interfaces.Integer_64 (Zone_Port_Value'First), Interfaces.Integer_64 (Zone_Port_Value'Last), Value);
      Item := Zone_Port_Value (Value);
   end Read_Zone_Port;

   procedure Read_Zone_Net
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Net_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Zone_Net");
      R.Expect (Source, Position, OK, " profile => ");
      Read_Zone_Network (Source, Position, OK, Item.profile);
      R.Expect (Source, Position, OK, " lan => ");
      R.Read_Boolean (Source, Position, OK, Item.lan);
      R.Expect (Source, Position, OK, " max_conn => ");
      Read_Zone_Connections (Source, Position, OK, Item.max_conn);
      R.Expect (Source, Position, OK, " listen_first => ");
      Read_Zone_Port (Source, Position, OK, Item.listen_first);
      R.Expect (Source, Position, OK, " listen_last => ");
      Read_Zone_Port (Source, Position, OK, Item.listen_last);
      R.Expect (Source, Position, OK, ")");
   end Read_Zone_Net;

   procedure Read_Zone_Auth
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Auth_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      Item := Zone_Auth_Value'First;
      if not OK then
         return;
      elsif R.Next_Is_Word (Source, Position, "Zone_Auth.None") then
         R.Expect_Word (Source, Position, OK, "Zone_Auth.None");
         Item := None;
      elsif R.Next_Is_Word (Source, Position, "Zone_Auth.Password") then
         R.Expect_Word (Source, Position, OK, "Zone_Auth.Password");
         Item := Password;
      elsif R.Next_Is_Word (Source, Position, "Zone_Auth.Hardware_Key") then
         R.Expect_Word (Source, Position, OK, "Zone_Auth.Hardware_Key");
         Item := Hardware_Key;
      elsif R.Next_Is_Word (Source, Position, "Zone_Auth.Federated_MFA") then
         R.Expect_Word (Source, Position, OK, "Zone_Auth.Federated_MFA");
         Item := Federated_MFA;
      else
         OK := False;
      end if;
   end Read_Zone_Auth;

   procedure Read_Zone_Unlock
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Unlock_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Zone_Unlock");
      R.Expect (Source, Position, OK, " auth => ");
      Read_Zone_Auth (Source, Position, OK, Item.auth);
      R.Expect (Source, Position, OK, " presence => ");
      R.Read_Boolean (Source, Position, OK, Item.presence);
      R.Expect (Source, Position, OK, " confirm => ");
      R.Read_Boolean (Source, Position, OK, Item.confirm);
      R.Expect (Source, Position, OK, ")");
   end Read_Zone_Unlock;

   procedure Read_Zone_Budget
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Budget_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
      Value : Interfaces.Integer_64;
   begin
      R.Read_Integer (Source, Position, OK, Interfaces.Integer_64 (Zone_Budget_Value'First), Interfaces.Integer_64 (Zone_Budget_Value'Last), Value);
      Item := Zone_Budget_Value (Value);
   end Read_Zone_Budget;

   procedure Read_Zone_Rank
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Zone_Rank_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
      Value : Interfaces.Integer_64;
   begin
      R.Read_Integer (Source, Position, OK, Interfaces.Integer_64 (Zone_Rank_Value'First), Interfaces.Integer_64 (Zone_Rank_Value'Last), Value);
      Item := Zone_Rank_Value (Value);
   end Read_Zone_Rank;

   procedure Read_Trust_Zone
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Trust_Zone_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Trust_Zone");
      R.Expect (Source, Position, OK, " label => ");
      R.Read_Text (Source, Position, OK, Item.label);
      R.Expect (Source, Position, OK, " principal => ");
      Read_Zone_Principal (Source, Position, OK, Item.principal);
      R.Expect (Source, Position, OK, " template => ");
      R.Read_Boolean (Source, Position, OK, Item.template);
      R.Expect (Source, Position, OK, " default => ");
      R.Read_Boolean (Source, Position, OK, Item.default);
      R.Expect (Source, Position, OK, " color => ");
      Read_Zone_RGB (Source, Position, OK, Item.color);
      R.Expect (Source, Position, OK, " storage => ");
      Read_Zone_Storage (Source, Position, OK, Item.storage);
      R.Expect (Source, Position, OK, " network => ");
      Read_Zone_Net (Source, Position, OK, Item.network);
      R.Expect (Source, Position, OK, " unlock => ");
      Read_Zone_Unlock (Source, Position, OK, Item.unlock);
      R.Expect (Source, Position, OK, " shielded => ");
      R.Read_Boolean (Source, Position, OK, Item.shielded);
      R.Expect (Source, Position, OK, " debug => ");
      R.Read_Boolean (Source, Position, OK, Item.debug);
      R.Expect (Source, Position, OK, " subdomains => ");
      Read_Zone_Budget (Source, Position, OK, Item.subdomains);
      R.Expect (Source, Position, OK, " rank => ");
      Read_Zone_Rank (Source, Position, OK, Item.rank);
      R.Expect (Source, Position, OK, " roles => ");
      R.Read_Text (Source, Position, OK, Item.roles);
      R.Expect (Source, Position, OK, " categories => ");
      R.Read_Text (Source, Position, OK, Item.categories);
      R.Expect (Source, Position, OK, ")");
   end Read_Trust_Zone;

   procedure Decode (Source : String; Item : out Trust_Zone_Value; Success : out Boolean) is
   begin
      Item := (others => <>);
      Success := R.Readable (Source) and then Source'Length in 1 .. R.Maximum_Canonical;
      if not Success then
         return;
      end if;
      declare
         Position : Positive := Source'First;
      begin
         Read_Trust_Zone (Source, Position, Success, Item);
         R.Finish (Source, Position, Success);
      end;
      if not Success then
         Item := (others => <>);
      end if;
   end Decode;
end CCL.Setting_Codecs.Trust_Zone;

