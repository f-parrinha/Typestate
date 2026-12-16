open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definitions 4.1.2 & 4.1.3 (bActions_t & actions_t) ==";

  check_actions "bActions_t None is empty" (bActions_t None) [];
  check_actions "bActions_t empty U_in is empty"
    (bActions_t (Some (U_in (In [])))) [];
  check_actions "bActions_t empty U_out is empty"
    (bActions_t (Some (U_out (Out [])))) [];

  check_actions "actions_t S0 in abp_sender"
    (actions_t abp_sender (st "S0"))
    [ act "msg" ];

  check_actions "actions_t S1 (InOut) in abp_sender"
    (actions_t abp_sender (st "S1"))
    [ act "ack"; act "msg" ];

  check_actions "actions_t R1 (OutIn) in abp_receiver"
    (actions_t abp_receiver (st "R1"))
    [ act "ack"; act "msg" ];

  check_actions "actions_t L1 in bitvote_leader"
    (actions_t bitvote_leader (st "L1"))
    [ act "vreq"; act "vack" ];

  check_actions "actions_t missing state is empty"
    (actions_t abp_sender (st "NoSuchState")) [];

  finish ()