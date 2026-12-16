open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let table t label rows =
  print_endline ("== " ^ label ^ " ==");
  List.iter (fun (s, ep) ->
    let d = S (st s) in
    check_bool (s ^ " isProd") (isProd t d DecisionSet.empty) ep) rows

let () =
  print_endline "== Definition 4.1.13 (isProd) ==";

  table fig43 "Figure 4.3"
    [ "S0", true;
      "S1", true;
      "S2", true;
      "S3", false;
      "S4", true;
      "S6", false ];

  table non_prod_cycle "Non-productive cycle"
    [ "A", false;
      "B", false ];

  check_bool "End isProd" (isProd fig43 End DecisionSet.empty) true;

  finish ()