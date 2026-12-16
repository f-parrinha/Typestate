open Typestate.Types
open Typestate.Definitions


(* ===================  Typestate Setup =================== *)


let st n = StateName n
let act n = { t = Other "void"; name = ActionName n;  params = [] }
let br n d =
  { a = act n; l = { r = Eps; preAssign = []; preds = [] };
    w = Dest d; postAssign = [] }



(* ===================  Transitions Setup =================== *)

let fig43 =
  Defs (st "S0", U_in (In [ br "a0" (S (st "S1")) ]),
  Defs (st "S1", U_in (In [ br "a1" (S (st "S2"));
                            br "a4" (S (st "S3"));
                            br "a5" (S (st "S6")) ]),
  Defs (st "S2", U_in (In [ br "a3" End ]),
  Defs (st "S3", U_in (In []),
  Defs (st "S4", U_in (In [ br "a3" (S (st "S2")) ]),
  Def  (st "S6", U_in (In [])))))))



(* ===================  Test =================== *)


(* Failure verification *)
let failures = ref 0
let check name got expected =
  if got = expected then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got %b, expected %b\n" name got expected
  end

(* Prints a table with test results *)
let table t label rows =
  print_endline ("== " ^ label ^ " ==");
  List.iter (fun (s, er, ep) ->
    let d = S (st s) in
    check (s ^ " isReach") (isReach t d DecisionSet.empty) er;
    check (s ^ " isProd")  (isProd  t d DecisionSet.empty) ep) rows


let () =
  table fig43 "Figure 4.3"
    [ "S0", true,  true;
      "S1", true,  true;
      "S2", true,  true;
      "S3", true,  false;
      "S4", false, true;
      "S6", true,  false ];

  if !failures > 0 then (Printf.printf "\n%d failure(s)\n" !failures; exit 1)
  else print_endline "\nall checks passed"