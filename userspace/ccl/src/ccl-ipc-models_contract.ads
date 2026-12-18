------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Models Service Contract (models.svc, Role 61)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pre-baked pure-CCL self-describing endpoint contract for models.svc
--  (role 61, com.cubit.models). Clients discover models.* automatically via
--  CCL.IPC.Descriptors with zero hand-written CCL glue.
------------------------------------------------------------------------------
pragma Ada_2022;

package CCL.IPC.Models_Contract with
   SPARK_Mode => On
is
   MODELS_SERVICE_ROLE : constant Unsigned_64 := 61;
   MODELS_ROLE_BADGE   : constant Unsigned_64 := 16#4D4F_4445_4C53_0001#;

   MODELS_TYPES : constant String :=
     "(type Spam_Verdict (enum Probably_Spam Probably_Not_Spam)) " &
     "(type Model_Locality (enum Local_Shielded Local_Standard Remote_LAN Remote_Cloud)) " &
     "(type Binding_Mode (enum Direct_Native LLM_Adapted))";

   MODELS_DESCRIPTOR : constant String :=
     MODELS_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.models"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256)) " &
     "    (Op ""list"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""bind"" (Value_Spec.Text 128) (Value_Spec.Text 192)) " &
     "    (Op ""classify-email"" (Value_Spec.Text 512) (Value_Spec.Text 256)) " &
     "    (Op ""policy-probe"" (Value_Spec.Text 64) (Value_Spec.Text 192)) " &
     "    (Op ""load-gguf"" (Value_Spec.Text 128) (Value_Spec.Text 256)) " &
     "    (Op ""generate"" (Value_Spec.Text 256) (Value_Spec.Text 512)) " &
     "    (Op ""summarize"" (Value_Spec.Text 512) (Value_Spec.Text 512)) " &
     "    (Op ""catalog"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""adapters"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""invoke-adapted"" (Value_Spec.Text 512) (Value_Spec.Text 512))])";

end CCL.IPC.Models_Contract;
