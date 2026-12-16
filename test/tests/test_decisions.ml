open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definitions 4.1.7 & 4.1.8 (decisions_t & enumLabels_t) ==";

  let a_login = act ~t:(Other "Res") "login" in
  check_labels "decisions_t login has success & failure"
    (decisions_t auth_server a_login (st "Unauth"))
    [ Some (lbl "success"); Some (lbl "failure") ];

  check_labels "decisions_t non-decision action yields {None}"
    (decisions_t auth_server (act "logoff") (st "Auth"))
    [ None ];

  check_labels "decisions_t unknown action yields {None}"
    (decisions_t auth_server (act "unknown") (st "Unauth"))
    [ None ];

  let empty_dec =
    Def (st "S", U_in (In [ dec_br "bad" [] ]))
  in
  check_labels "decisions_t empty Decision list yields {None}"
    (decisions_t empty_dec (act ~t:Boolean "bad") (st "S"))
    [ None ];

  check_labels "enumLabels_t Boolean has true & false"
    (enumLabels_t Boolean)
    [ Some (lbl "true"); Some (lbl "false") ];

  check_labels "enumLabels_t Enum [ON; OFF]"
    (enumLabels_t (Enum [ "ON"; "OFF" ]))
    [ Some (lbl "ON"); Some (lbl "OFF") ];

  check_labels "enumLabels_t empty Enum yields {None}"
    (enumLabels_t (Enum []))
    [ None ];

  check_labels "enumLabels_t Other yields {None}"
    (enumLabels_t (Other "void"))
    [ None ];

  finish ()