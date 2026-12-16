(*
 *
 *  Utils : Helper functions used by the different tests
 *
 *)



open Typestate.Types
open Typestate.Definitions


let failures = ref 0

let check_bool name got expected =
  if got = expected then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got %b, expected %b\n" name got expected
  end

let check_str name got expected =
  if got = expected then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got \"%s\", expected \"%s\"\n" name got expected
  end

let check_int name got expected =
  if got = expected then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got %d, expected %d\n" name got expected
  end

let check_float_approx ?(tol = 1e-9) name got expected =
  if Float.abs (got -. expected) < tol then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got %g, expected %g (tol %g)\n" name got expected tol
  end

let check_sset name got expected_list =
  let got_l = SSet.elements got in
  let exp_l = List.sort_uniq String.compare expected_list in
  if got_l = exp_l then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got [%s], expected [%s]\n"
      name (String.concat "; " got_l) (String.concat "; " exp_l)
  end

let check_labels name got expected_list =
  let show_lbl = function
    | None -> "None"
    | Some (DecisionLabel s) -> "Some " ^ s
  in
  let got_l = LabelsSet.elements got in
  let exp_l = List.sort_uniq (Option.compare compare) expected_list in
  if got_l = exp_l then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got [%s], expected [%s]\n"
      name
      (String.concat "; " (List.map show_lbl got_l))
      (String.concat "; " (List.map show_lbl exp_l))
  end

let check_actions name got expected_list =
  let show_act a =
    let ActionName n = a.name in
    n
  in
  let got_l = ActionSet.elements got in
  let exp_l = List.sort_uniq compare expected_list in
  if got_l = exp_l then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: got [%s], expected [%s]\n"
      name
      (String.concat "; " (List.map show_act got_l))
      (String.concat "; " (List.map show_act exp_l))
  end

let finish () =
  if !failures > 0 then begin
    Printf.printf "\n%d failure(s)\n" !failures;
    exit 1
  end else
    print_endline "\nall checks passed"



    
(* =================== AST Builders =================== *)

let st n = StateName n
let act ?(t = Other "void") ?(params = []) n =
  { t; name = ActionName n; params }

let lbl s = DecisionLabel s
let var s = VarName s
let cst s = ConstName s
let key s = Key s

let br ?(t = Other "void") ?(params = []) ?(r = Eps) ?(pre = []) ?(preds = [])
       ?(post = []) name w =
  { a = act ~t ~params name;
    l = { r; preAssign = pre; preds };
    w;
    postAssign = post }

let dest_br ?(t = Other "void") ?(params = []) ?(r = Eps) ?(pre = [])
            ?(preds = []) ?(post = []) name d =
  br ~t ~params ~r ~pre ~preds ~post name (Dest d)

let dec_br ?(t = Boolean) ?(params = []) ?(r = Eps) ?(pre = [])
           ?(preds = []) ?(post = []) name pairs =
  br ~t ~params ~r ~pre ~preds ~post name
    (Decision (List.map (fun (o, d) -> (lbl o, d)) pairs))
