open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== start & Definition 4.1.1 (def_t) ==";

  let StateName s0 = start abp_sender in
  check_str "start of abp_sender is S0" s0 "S0";

  let StateName s_only = start (Def (st "Only", U_in (In []))) in
  check_str "start of single Def is Only" s_only "Only";

  check_bool "def_t finds S0 in abp_sender"
    (Option.is_some (def_t abp_sender (st "S0"))) true;

  check_bool "def_t finds tail state L2 in bitvote_leader"
    (Option.is_some (def_t bitvote_leader (st "L2"))) true;

  check_bool "def_t returns None for unknown state"
    (def_t abp_sender (st "Missing") = None) true;

  let expected_first = Some (U_in (In [ dest_br "first_act" End ])) in
  check_bool "def_t returns first matching state when duplicated"
    (def_t duplicated_states (st "S0") = expected_first) true;

  finish ()