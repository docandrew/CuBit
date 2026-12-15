-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Kernel_Note with SPARK_Mode => Off is

   function Running_Identity return KIA.Kernel_Identity is
   begin
      return KIA.Make_Identity
        (Major              => Build.VERSION_MAJOR,
         Minor              => Build.VERSION_MINOR,
         Patch              => Build.VERSION_PATCH,
         ABI_Major          => KSA.ABI_Major,
         ABI_Minor          => KSA.ABI_Minor,
         Min_From_ABI_Major => 1,
         Commit_Str         => Build.COMMIT,
         Source_Hash_Str    => Build.HASH,
         Package_ID         => Build.PACKAGE_ID,
         Security_Version   => Build.SECURITY_VERSION);
   end Running_Identity;

end Kernel_Note;
