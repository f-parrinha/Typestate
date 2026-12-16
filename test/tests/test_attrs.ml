open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definition 4.1.5 (attrs_t & projections) ==";

  let a_vack = act "vack" in
  let l1 = st "L1" in

  check_bool "attrs_t finds vack in L1"
    (Option.is_some (attrs_t bitvote_leader a_vack l1)) true;

  check_bool "returnType_t vack is void"
    (returnType_t bitvote_leader a_vack l1 = Some (Other "void")) true;

  (match ratio_t bitvote_leader a_vack l1 with
   | Some (Ratio r) -> check_float_approx "ratio_t vack is 0.5" r 0.5
   | _ ->
     incr failures;
     Printf.printf "FAIL ratio_t vack: expected Some (Ratio 0.5)\n");

  check_bool "ratio_t vwb in L2 is Some Eps"
    (ratio_t bitvote_leader (act "vwb") (st "L2") = Some Eps) true;

  check_bool "preAssign_t vack is [A1]"
    (preAssign_t bitvote_leader a_vack l1 = Some [ key "A1" ]) true;

  check_bool "preds_t vack is [P1]"
    (preds_t bitvote_leader a_vack l1 = Some [ key "P1" ]) true;

  check_bool "postAssign_t vack is [A3; A4]"
    (postAssign_t bitvote_leader a_vack l1 = Some [ key "A3"; key "A4" ]) true;

  check_bool "dest_t vack is Some (Dest (S L2))"
    (dest_t bitvote_leader a_vack l1 = Some (Dest (S (st "L2")))) true;

  check_bool "attrs_t missing action returns None"
    (attrs_t bitvote_leader (act "nonexistent") l1 = None) true;

  check_bool "attrs_t missing state returns None"
    (attrs_t bitvote_leader a_vack (st "Missing") = None) true;

  finish ()