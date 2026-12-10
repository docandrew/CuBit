pragma Ada_2022;
with CCL.Setting_Codecs.Trust_Policy;

package CCL.Trust_Policy_Settings with SPARK_Mode, Pure is
   subtype Value is CCL.Setting_Codecs.Trust_Policy.Trust_Policy_Value;

   procedure Decode (Source : String; Item : out Value; Success : out Boolean)
     renames CCL.Setting_Codecs.Trust_Policy.Decode;
end CCL.Trust_Policy_Settings;
