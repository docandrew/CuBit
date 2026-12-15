--  Trust Zone definitions as typed CCL settings (`trust.zone.<key>`, CTX-002):
--  procmgr reads every user-facing Zone and principal template from config.svc
--  at boot instead of hardcoding zone names, asset paths, or role allowlists.
--  Entries with `template => false` (default) materialize at boot; entries
--  with `template => true` define runtime spawn templates per Zone_Principal
--  (for adding users, Kids zones, Ephemeral Guests, or Server SSO/Agent seats).
package CCL.Interfaces.Trust_Zone with SPARK_Mode, Pure is
   TYPE_SOURCE : constant String :=
     "(type Zone_Channel (range 0 255)) " &
     "(type Zone_RGB (record (red Zone_Channel) (green Zone_Channel) (blue Zone_Channel))) " &
     "(type Zone_Principal (enum Standard_User Machine_Owner Admin_User Autonomous_Agent Ephemeral_Guest)) " &
     "(type Zone_Network (enum None Public_Web Standard)) " &
     "(type Zone_Auth (enum None Password Hardware_Key Federated_MFA)) " &
     "(type Zone_Rank (range 0 3)) " &
     "(type Zone_Connections (range 0 256)) " &
     "(type Zone_Port (range 0 65535)) " &
     "(type Zone_Budget (range 0 4)) " &
     "(type Zone_Storage (record " &
     "(home String) " &
     "(rw String """") " &
     "(ro String """") " &
     "(ephemeral Boolean false) " &
     "(sys_ro Boolean true))) " &
     "(type Zone_Net (record " &
     "(profile Zone_Network Zone_Network.Standard) " &
     "(lan Boolean true) " &
     "(max_conn Zone_Connections 128) " &
     "(listen_first Zone_Port 0) " &
     "(listen_last Zone_Port 0))) " &
     "(type Zone_Unlock (record " &
     "(auth Zone_Auth Zone_Auth.None) " &
     "(presence Boolean false) " &
     "(confirm Boolean false))) " &
     "(type Trust_Zone (record " &
     "(label String) " &
     "(principal Zone_Principal Zone_Principal.Standard_User) " &
     "(template Boolean false) " &
     "(default Boolean false) " &
     "(color Zone_RGB) " &
     "(storage Zone_Storage) " &
     "(network Zone_Net) " &
     "(unlock Zone_Unlock) " &
     "(shielded Boolean false) " &
     "(debug Boolean false) " &
     "(subdomains Zone_Budget 2) " &
     "(rank Zone_Rank 0) " &
     "(roles String """") " &
     "(categories String """")))";
   ROOT_TYPE_NAME : constant String := "Trust_Zone";
end CCL.Interfaces.Trust_Zone;
