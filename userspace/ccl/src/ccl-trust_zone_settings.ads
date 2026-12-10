--  Shared typed-setting adapter for `trust.zone.*` (settings/trust.ccl,
--  CTX-002): re-exports the generated SPARK decoder under the (Value, Decode)
--  shape expected by CuBit.Settings.Family.
pragma Ada_2022;
with CCL.Setting_Codecs.Trust_Zone;

package CCL.Trust_Zone_Settings with SPARK_Mode, Pure is
   subtype Value is CCL.Setting_Codecs.Trust_Zone.Trust_Zone_Value;

   procedure Decode (Source : String; Item : out Value; Success : out Boolean)
     renames CCL.Setting_Codecs.Trust_Zone.Decode;
end CCL.Trust_Zone_Settings;
