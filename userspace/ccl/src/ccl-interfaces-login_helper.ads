------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  First-class CCL Login Helper interface types and endpoint descriptor
--  (modeled after CCL.Interfaces.Desktop_Launch & CCL.IPC.Models_Contract).
--
--  @description
--  Defines distinct nominal CCL types for Login Helpers so connections,
--  one-shot loan tickets, secret references, account usernames, IMAP tags,
--  verified peers, protocols, and login outcomes can never be confused at
--  the CCL or IPC contract boundary.
------------------------------------------------------------------------------
pragma Ada_2022;

package CCL.Interfaces.Login_Helper with
   Pure,
   SPARK_Mode => On
is
   TYPE_SOURCE : constant String :=
     "(type Login_Protocol (enum IMAP_Login SMTP_Auth_Plain HTTP_Bearer HTTP_Basic HTTP_API_Key SSH_Ed25519)) " &
     "(type TLS_Connection_ID (record (id Integer))) " &
     "(type Login_Loan_Ticket (record (connection TLS_Connection_ID) (token Integer))) " &
     "(type Secret_Ref (record (name String))) " &
     "(type Account_Username (record (value String))) " &
     "(type IMAP_Tag (record (value String))) " &
     "(type Verified_Peer (record (host String) (port Integer))) " &
     "(type Login_Request (record " &
     "  (connection TLS_Connection_ID) " &
     "  (loan Login_Loan_Ticket) " &
     "  (protocol Login_Protocol) " &
     "  (secret Secret_Ref) " &
     "  (username Account_Username) " &
     "  (imap_tag IMAP_Tag))) " &
     "(type Login_Outcome (enum " &
     "  Authenticated Auth_Rejected Protocol_Error Secret_Denied " &
     "  Loan_Invalid Peer_Mismatch Timed_Out Helper_Unavailable)) " &
     "(type Login_Result (record (outcome Login_Outcome) (server_detail String))) " &
     "(type SSH_Public_Key_Request (record (secret Secret_Ref))) " &
     "(type SSH_Public_Key_Result (record (outcome Login_Outcome) (public_key String))) " &
     "(type SSH_Sign_Request (record (secret Secret_Ref) (to_sign String))) " &
     "(type SSH_Sign_Result (record (outcome Login_Outcome) (signature String)))";

   IMAP_LOGIN_DESCRIPTOR : constant String :=
     TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.login-helper.imap@1"" " &
     "  tier => Role_Tier.Interface " &
     "  ops => [" &
     "    (Op ""authenticate"" " &
     "        (Value_Spec.Object ""Login_Request"") " &
     "        (Value_Spec.Object ""Login_Result""))])";

   SMTP_LOGIN_DESCRIPTOR : constant String :=
     TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.login-helper.smtp@1"" " &
     "  tier => Role_Tier.Interface " &
     "  ops => [" &
     "    (Op ""authenticate"" " &
     "        (Value_Spec.Object ""Login_Request"") " &
     "        (Value_Spec.Object ""Login_Result""))])";

   HTTP_AUTH_DESCRIPTOR : constant String :=
     TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.login-helper.http@1"" " &
     "  tier => Role_Tier.Interface " &
     "  ops => [" &
     "    (Op ""authenticate"" " &
     "        (Value_Spec.Object ""Login_Request"") " &
     "        (Value_Spec.Object ""Login_Result""))])";

   SSH_SIGN_DESCRIPTOR : constant String :=
     TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.login-helper.ssh@1"" " &
     "  tier => Role_Tier.Interface " &
     "  ops => [" &
     "    (Op ""get-public-key"" " &
     "        (Value_Spec.Object ""SSH_Public_Key_Request"") " &
     "        (Value_Spec.Object ""SSH_Public_Key_Result"")) " &
     "    (Op ""sign-userauth"" " &
     "        (Value_Spec.Object ""SSH_Sign_Request"") " &
     "        (Value_Spec.Object ""SSH_Sign_Result""))])";

   ROOT_REQUEST_TYPE : constant String := "Login_Request";
   ROOT_RESULT_TYPE  : constant String := "Login_Result";
end CCL.Interfaces.Login_Helper;
