--  Machine-wide Trust Domain authentication policy (`trust.policy`, CTX-002):
--  lets each machine owner / administrator choose the minimum Principal Claims
--  evidence required to delegate Admin_Control roles (Password for machines
--  without hardware keys, Hardware_Key for YubiKey workstations, or
--  Federated_MFA for SSO-backed Server deployments).
package CCL.Interfaces.Trust_Policy with SPARK_Mode, Pure is
   TYPE_SOURCE : constant String :=
     "(type Policy_Auth (enum Password Hardware_Key Federated_MFA)) " &
     "(type Trust_Policy (record " &
     "(admin_min_auth Policy_Auth Policy_Auth.Password) " &
     "(require_admin_presence Boolean false) " &
     "(require_admin_confirm Boolean false)))";
   ROOT_TYPE_NAME : constant String := "Trust_Policy";
end CCL.Interfaces.Trust_Policy;
