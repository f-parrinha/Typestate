open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definition 4.1.11 (trs) ==";

  let auth_trs = trs auth_server in
  check_int "auth_server has 3 transitions" (List.length auth_trs) 3;
  check_bool "auth_server has (Unauth, login, Some success, S Auth)"
    (List.mem (st "Unauth", act ~t:(Other "Res") "login", Some (lbl "success"), S (st "Auth")) auth_trs)
    true;
  check_bool "auth_server has (Unauth, login, Some failure, S Unauth)"
    (List.mem (st "Unauth", act ~t:(Other "Res") "login", Some (lbl "failure"), S (st "Unauth")) auth_trs)
    true;
  check_bool "auth_server has (Auth, logoff, None, S Unauth)"
    (List.mem (st "Auth", act "logoff", None, S (st "Unauth")) auth_trs)
    true;

  let abp_trs = trs abp_sender in
  check_int "abp_sender has 3 transitions" (List.length abp_trs) 3;

  let empty_trs = trs (Def (st "Empty", U_in (In []))) in
  check_int "empty state has 0 transitions" (List.length empty_trs) 0;

  finish ()