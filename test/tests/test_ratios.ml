open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definition 4.1.6 (ratios_t) ==";

  check_int "ratios_t S0 in abp_sender has 1 entry"
    (List.length (ratios_t abp_sender (st "S0"))) 1;
  check_float_approx "ratios_t S0 entry is 1.0"
    (List.hd (ratios_t abp_sender (st "S0"))) 1.0;

  let s1_rs = ratios_t abp_sender (st "S1") in
  check_int "ratios_t S1 filters out Eps" (List.length s1_rs) 1;
  check_float_approx "ratios_t S1 remaining ratio is 1.0" (List.hd s1_rs) 1.0;

  let r1_rs = ratios_t abp_receiver (st "R1") in
  check_int "ratios_t R1 keeps duplicate 0.5 ratios" (List.length r1_rs) 2;
  check_float_approx "ratios_t R1 sum is 1.0"
    (List.fold_left ( +. ) 0.0 r1_rs) 1.0;

  check_int "ratios_t L2 (all Eps) is []"
    (List.length (ratios_t bitvote_leader (st "L2"))) 0;

  check_int "ratios_t missing state is []"
    (List.length (ratios_t abp_sender (st "Nope"))) 0;

  finish ()