open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let table t label rows =
  print_endline ("== " ^ label ^ " ==");
  List.iter (fun (s, er) ->
    let d = S (st s) in
    check_bool (s ^ " isReach") (isReach t d DecisionSet.empty) er) rows

let () =
  print_endline "== Definition 4.1.12 (isReach) ==";

  table fig43 "Figure 4.3"
    [ "S0", true;
      "S1", true;
      "S2", true;
      "S3", true;
      "S4", false;
      "S6", true ];

  table non_prod_cycle "Non-productive cycle"
    [ "A", true;
      "B", true ];

  finish ()