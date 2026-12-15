------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Fail-closed admission-only allowlist for privileged compositor layer roles
--  (App_Overlay, Bottom, Input_Method, Assistive_Overlay).
--
--  @description
--  No external application is admitted to overlay, input-method, or assistive
--  layers by default. An application's procmgr-authenticated manifest identity
--  must match an explicit allowlist entry byte-for-byte (no wildcards or
--  prefix globs) for the exact requested role.
------------------------------------------------------------------------------
pragma Ada_2022;
with Compositor_Layer_Stack;

package Compositor_Layer_Policy with SPARK_Mode, Pure is
   package CLS renames Compositor_Layer_Stack;
   use type CLS.Surface_Role, CLS.Admission_Decision;

   Max_Identity_Length : constant := 96;
   Max_Overlay_Entries : constant := 32;

   subtype Identity_Length is Natural range 0 .. Max_Identity_Length;
   subtype Identity_Buffer is String (1 .. Max_Identity_Length);

   type Identity_Entry is record
      Text   : Identity_Buffer := [others => ' '];
      Length : Identity_Length := 0;
   end record;

   Empty_Identity : constant Identity_Entry := (Text => [others => ' '], Length => 0);

   subtype Overlay_Count is Natural range 0 .. Max_Overlay_Entries;
   subtype Overlay_Index is Positive range 1 .. Max_Overlay_Entries;
   type Overlay_Table is array (Overlay_Index) of Identity_Entry;

   type Policy is record
      Overlays      : Overlay_Table := [others => (Text => [others => ' '], Length => 0)];
      Overlay_Len   : Overlay_Count := 0;
      Input_Method  : Identity_Entry := (Text => [others => ' '], Length => 0);
      Assistive     : Identity_Entry := (Text => [others => ' '], Length => 0);
   end record;

   --  Fail-closed default: zero overlays, no input-method, no assistive provider.
   Default_Policy : constant Policy :=
     (Overlays     => [others => (Text => [others => ' '], Length => 0)],
      Overlay_Len  => 0,
      Input_Method => (Text => [others => ' '], Length => 0),
      Assistive    => (Text => [others => ' '], Length => 0));

   --  Valid manifest identity characters: ASCII printable non-whitespace,
   --  no commas/semicolons/wildcards (prevents glob or delimiter injection).
   function Valid_Identity_Char (C : Character) return Boolean is
     (C in '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '.' | '-' | '_' | ':' | '/');

   function Valid_Identity (Text : String) return Boolean is
     (Text'Length in 1 .. Max_Identity_Length
      and then (for all C of Text => Valid_Identity_Char (C)));

   function Matches (Entry_Item : Identity_Entry; Identity : String) return Boolean is
     (Entry_Item.Length > 0
      and then Identity'Length = Entry_Item.Length
      and then (for all I in 0 .. Entry_Item.Length - 1 =>
                  Entry_Item.Text (1 + I) = Identity (Identity'First + I)));

   function Is_Overlay_Allowed (P : Policy; Identity : String) return Boolean;
   function Is_Input_Method_Allowed (P : Policy; Identity : String) return Boolean is
     (Valid_Identity (Identity) and then Matches (P.Input_Method, Identity));
   function Is_Assistive_Allowed (P : Policy; Identity : String) return Boolean is
     (Valid_Identity (Identity) and then Matches (P.Assistive, Identity));

   --  Parse comma/whitespace/newline-delimited exact manifest identities from
   --  Config (desktop.layers.overlays). Invalid or overlong tokens are ignored
   --  (fail-closed); existing list is replaced atomically.
   procedure Load_Overlay_Allowlist (P : in out Policy; Source : String);

   --  Add/remove one exact manifest identity from the overlay allowlist.
   procedure Admit_Overlay (P : in out Policy; Identity : String; Added : out Boolean);
   procedure Revoke_Overlay (P : in out Policy; Identity : String);

   --  Configure the single user-chosen Input_Method (OSK) or Assistive provider.
   --  Empty or invalid string clears the provider (fail-closed).
   procedure Set_Input_Method_Provider (P : in out Policy; Identity : String);
   procedure Set_Assistive_Provider (P : in out Policy; Identity : String);

   function Evaluate
     (P                : Policy;
      Role             : CLS.Surface_Role;
      Is_System_Domain : Boolean;
      Described        : Boolean;
      Identity         : String;
      Config_Valid     : Boolean) return CLS.Admission_Decision
   is
     (CLS.Evaluate_Admission
        (Role             => Role,
         Is_System_Domain => Is_System_Domain,
         Has_Identity     => Described and then Valid_Identity (Identity),
         Allow_Overlay    => Described and then Is_Overlay_Allowed (P, Identity),
         Allow_Input_Meth => Described and then Is_Input_Method_Allowed (P, Identity),
         Allow_Assistive  => Described and then Is_Assistive_Allowed (P, Identity),
         Config_Valid     => Config_Valid))
     with Post =>
       (if not Described and then Role in CLS.Bottom_Layer | CLS.App_Overlay_Layer
          | CLS.Input_Method_Layer | CLS.Assistive_Overlay_Layer
        then Evaluate'Result /= CLS.Admit);
end Compositor_Layer_Policy;
