-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Zone_Config with
   SPARK_Mode => On
is
   use type DP.Path_Segment_Id;
   use type DP.Principal_Kind;
   use type DP.Auth_Strength;
   use type TZ.Zone_Budget_Value;

   function Is_Separator (C : Character) return Boolean is
     (C = ' ' or else C = ',' or else C = ASCII.HT);

   procedure Parse_Numeric_Role
     (Token : String;
      Found : out Boolean;
      ID    : out Unsigned_32)
   with Global => null
   is
      Prefix : constant String := "role:";
      Acc    : Unsigned_32 := 0;
      Digit  : Unsigned_32;
      Start  : Integer;
   begin
      Found := False;
      ID := 0;
      if Token'Length < Prefix'Length + 1 or else Token'Length > Prefix'Length + 3 then
         return;
      end if;
      for I in 0 .. Prefix'Length - 1 loop
         if Token (Token'First + I) /= Prefix (Prefix'First + I) then
            return;
         end if;
      end loop;

      Start := Token'First + Prefix'Length;
      for I in Start .. Token'Last loop
         pragma Loop_Invariant (Acc <= 999);
         if Token (I) not in '0' .. '9' then
            return;
         end if;
         Digit := Unsigned_32 (Character'Pos (Token (I)) - Character'Pos ('0'));
         if Acc > 99 then
            return;
         end if;
         Acc := Acc * 10 + Digit;
      end loop;

      if Acc >= 1 and then Acc <= Unsigned_32 (DP.Service_Role_Index'Last) then
         Found := True;
         ID := Acc;
      end if;
   end Parse_Numeric_Role;

   procedure Parse_Role_Name
     (Token       : String;
      Allow_Admin : Boolean;
      Found       : out Boolean;
      Role        : out DP.Service_Role_Index)
   is
      Cat_Found : Boolean;
      Cat_ID    : Unsigned_32;
      Cat_Tier  : SR.Role_Tier;
      Num_Found : Boolean;
      Num_ID    : Unsigned_32;
   begin
      Found := False;
      Role := DP.Role_Desktop;

      SR.Lookup_Service (Token, Cat_Found, Cat_ID, Cat_Tier);
      if Cat_Found then
         if Cat_ID <= Unsigned_32 (DP.Service_Role_Index'Last)
           and then Cat_Tier /= SR.TCB_Hardware
           and then (Allow_Admin or else Cat_Tier /= SR.Admin_Control)
         then
            Role := DP.Service_Role_Index (Cat_ID);
            Found := True;
         end if;
         return;
      end if;

      Parse_Numeric_Role (Token, Num_Found, Num_ID);
      if Num_Found
        and then Num_ID <= Unsigned_32 (DP.Service_Role_Index'Last)
      then
         Cat_Tier := SR.Catalog_Tier_Of (Num_ID);
         if Cat_Tier /= SR.TCB_Hardware
           and then (Allow_Admin or else Cat_Tier /= SR.Admin_Control)
         then
            Role := DP.Service_Role_Index (Num_ID);
            Found := True;
         end if;
      end if;
   end Parse_Role_Name;

   function Parse_Role_Set
     (Text        : String;
      Allow_Admin : Boolean := False) return DP.Role_Set
   is
      Result : DP.Role_Set := [others => False];
      Pos    : Integer := Text'First;
      Start  : Integer;
      Stop   : Integer;
      Found  : Boolean;
      Role   : DP.Service_Role_Index;
   begin
      if Text'Length = 0 then
         return Result;
      end if;
      while Pos <= Text'Last loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in Text'Range);
         pragma Loop_Invariant
           (for all R in DP.Service_Role_Index =>
              (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.TCB_Hardware then
                  not Result (R)));
         pragma Loop_Invariant
           (if not Allow_Admin then
              (for all R in DP.Service_Role_Index =>
                 (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.Admin_Control then
                     not Result (R))));

         declare
            Entry_Pos : constant Integer := Pos;
         begin
            while Pos <= Text'Last and then Is_Separator (Text (Pos)) loop
               pragma Loop_Variant (Increases => Pos);
               pragma Loop_Invariant (Pos in Entry_Pos .. Text'Last);
               exit when Pos = Text'Last;
               Pos := Pos + 1;
            end loop;
            exit when Pos > Text'Last or else Is_Separator (Text (Pos));

            Start := Pos;
            Stop := Pos;
            while Stop < Text'Last and then not Is_Separator (Text (Stop + 1)) loop
               pragma Loop_Variant (Increases => Stop);
               pragma Loop_Invariant (Stop in Start .. Text'Last);
               Stop := Stop + 1;
            end loop;

            if Text (Start .. Stop) = "*" then
               for R in DP.Service_Role_Index range 1 .. DP.Role_Device_Observer loop
                  pragma Loop_Invariant
                    (for all K in DP.Service_Role_Index =>
                       (if SR.Catalog_Tier_Of (Unsigned_32 (K)) = SR.TCB_Hardware then
                           not Result (K)));
                  pragma Loop_Invariant
                    (if not Allow_Admin then
                       (for all K in DP.Service_Role_Index =>
                          (if SR.Catalog_Tier_Of (Unsigned_32 (K)) = SR.Admin_Control then
                              not Result (K))));
                  if SR.Catalog_Tier_Of (Unsigned_32 (R)) /= SR.TCB_Hardware
                    and then (Allow_Admin
                              or else SR.Catalog_Tier_Of (Unsigned_32 (R)) /= SR.Admin_Control)
                  then
                     Result (R) := True;
                  end if;
               end loop;
            else
               Parse_Role_Name (Text (Start .. Stop), Allow_Admin, Found, Role);
               if Found
                 and then SR.Catalog_Tier_Of (Unsigned_32 (Role)) /= SR.TCB_Hardware
                 and then (Allow_Admin
                           or else SR.Catalog_Tier_Of (Unsigned_32 (Role)) /= SR.Admin_Control)
               then
                  Result (Role) := True;
               end if;
            end if;

            exit when Stop = Text'Last;
            Pos := Stop + 1;
         end;
      end loop;
      return Result;
   end Parse_Role_Set;

   procedure To_Domain_Spec
     (Cfg          : TZ.Trust_Zone_Value;
      Segment_Slot : DP.Path_Segment_Id;
      Principal    : out DP.Principal_Kind;
      Spec         : out DP.Domain_Spec;
      Accent_RGB   : out Unsigned_32;
      Valid        : out Boolean;
      Auth_Floor   : DP.Admin_Auth_Policy := DP.Password_Admin_Policy)
   is
      Label_Str   : constant String := CR.Image (Cfg.label);
      Home_Str    : constant String := CR.Image (Cfg.storage.home);
      Roles_Str   : constant String := CR.Image (Cfg.roles);
      Roles       : DP.Role_Set;
      Kinds       : SL.Kind_Set :=
        [SL.Service | SL.Offerable_Self | SL.Render | SL.Display_Timing => True,
         others => False];
      Net         : DP.Network_Ceiling;
      Unlock      : DP.Claim_Requirement;
      Allow_Admin : Boolean;
      Seg         : constant DP.Path_Segment_Id :=
        (if Segment_Slot = DP.No_Segment then 1 else Segment_Slot);
   begin
      Principal := To_Principal_Kind (Cfg.principal);
      Spec := (others => <>);
      Accent_RGB :=
        Shift_Left (Unsigned_32 (Cfg.color.red), 16)
        or Shift_Left (Unsigned_32 (Cfg.color.green), 8)
        or Unsigned_32 (Cfg.color.blue);
      Valid := False;

      if Label_Str'Length = 0 or else Label_Str'Length > 24 then
         return;
      end if;
      if not Safe_Place_Path (Home_Str) then
         return;
      end if;

      case Cfg.unlock.auth is
         when TZ.None =>
            Unlock :=
              (Require_Auth           => False,
               Min_Auth               => DP.Unauthenticated,
               Require_Local_Presence => Cfg.unlock.presence,
               Require_Recent_Confirm => Cfg.unlock.confirm);
         when TZ.Password =>
            Unlock :=
              (Require_Auth           => True,
               Min_Auth               => DP.Password_Or_PIN,
               Require_Local_Presence => Cfg.unlock.presence,
               Require_Recent_Confirm => Cfg.unlock.confirm);
         when TZ.Hardware_Key =>
            Unlock :=
              (Require_Auth           => True,
               Min_Auth               => DP.Hardware_Key,
               Require_Local_Presence => Cfg.unlock.presence,
               Require_Recent_Confirm => Cfg.unlock.confirm);
         when TZ.Federated_MFA =>
            Unlock :=
              (Require_Auth           => True,
               Min_Auth               => DP.Federated_MFA,
               Require_Local_Presence => Cfg.unlock.presence,
               Require_Recent_Confirm => Cfg.unlock.confirm);
      end case;

      Allow_Admin :=
        Principal in DP.Machine_Owner | DP.Admin_User
        and then Unlock.Require_Auth
        and then Unlock.Min_Auth >= DP.Password_Or_PIN
        and then Unlock.Min_Auth >= Auth_Floor.Min_Auth
        and then (if Auth_Floor.Require_Local_Presence then
                     Unlock.Require_Local_Presence)
        and then (if Auth_Floor.Require_Recent_Confirm then
                     Unlock.Require_Recent_Confirm);

      Roles := Parse_Role_Set (Roles_Str, Allow_Admin => Allow_Admin);

      --  Enable SL.Observation when any observation-classified role (or
      --  dynamically assigned role outside the built-in range) is enabled.
      if Roles (DP.Role_Log_Observer)
        or else Roles (DP.Role_Log_Control)
        or else Roles (DP.Role_Metrics_Observer)
        or else Roles (DP.Role_Process_Observer)
        or else Roles (DP.Role_Debug_Session)
        or else Roles (DP.Role_Power_Sources)
        or else Roles (DP.Role_Snapshots_Observer)
        or else Roles (DP.Role_Snapshots_Control)
        or else Roles (DP.Role_Device_Observer)
        or else (for some R in 62 .. DP.Service_Role_Index'Last => Roles (R))
      then
         Kinds (SL.Observation) := True;
      end if;

      --  Enable SL.Startup_Only_Control ONLY for zones that pass the machine's
      --  admin delegation policy (each individual role still requires explicit
      --  membership in Allowed_Roles and runtime Role_Tier verification).
      if Allow_Admin then
         Kinds (SL.Startup_Only_Control) := True;
      end if;

      case Cfg.network.profile is
         when TZ.None =>
            Net := DP.No_Network_Ceiling;
         when TZ.Public_Web =>
            Kinds (SL.Outbound_Network) := True;
            Net :=
              (Profile           => DP.Public_Web_Only,
               Allow_LAN         => False,
               Max_Connections   => Natural (Cfg.network.max_conn),
               Allow_Listen      => False,
               Listen_Port_First => DP.No_Port,
               Listen_Port_Last  => DP.No_Port);
         when TZ.Standard =>
            Kinds (SL.Outbound_Network) := True;
            declare
               Can_Listen : constant Boolean :=
                 Cfg.network.listen_first >= 1
                 and then Cfg.network.listen_first <= Cfg.network.listen_last;
            begin
               Net :=
                 (Profile           => DP.Standard_Outbound,
                  Allow_LAN         => Cfg.network.lan,
                  Max_Connections   => Natural (Cfg.network.max_conn),
                  Allow_Listen      => Can_Listen,
                  Listen_Port_First => (if Can_Listen then DP.Port_Number (Cfg.network.listen_first) else DP.No_Port),
                  Listen_Port_Last  => (if Can_Listen then DP.Port_Number (Cfg.network.listen_last) else DP.No_Port));
            end;
      end case;

      Spec :=
        (Envelope =>
           (Kinds               => Kinds,
            Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
            Allowed_Roles       => Roles,
            Storage             =>
              (Has_Root        => True,
               Root_Path       =>
                 (Depth    => 2,
                  Segments => [1 => DR.Seg_Domains, 2 => Seg, others => DP.No_Segment]),
               Allow_Write     => True,
               Allow_System_RO => Cfg.storage.sys_ro,
               Ephemeral       => Cfg.storage.ephemeral,
               Quota_Bytes     => 0),
            Network             => Net,
            Allow_Debug_Observe => Cfg.debug,
            Allow_Subdomains    => Cfg.subdomains > 0,
            Subdomain_Budget    => DP.Subdomain_Depth (Cfg.subdomains)),
         Shielded      => Cfg.shielded,
         Rank          => DP.Classification_Rank (Cfg.rank),
         Unlock_Claims => Unlock);
      Valid := True;
   end To_Domain_Spec;

end Zone_Config;
