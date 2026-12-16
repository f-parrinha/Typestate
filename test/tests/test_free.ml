open Typestate.Types
open Typestate.Definitions
open Tests.Test_utils
open Tests.Test_examples

let () =
  print_endline "== Definition 4.1.9 (free) ==";

  check_sset "free (Int 42) is empty" (free (E (Int 42))) [];
  check_sset "free (Bool true) is empty" (free (P (Bool true))) [];
  check_sset "free (Var x) is {x}" (free (E (Var (var "x")))) [ "x" ];
  check_sset "free (Const n) is {n}" (free (E (Const (cst "n")))) [ "n" ];

  (* Thesis example: e1 = v1 + c1 * 2 *)
  let e1 = E (Bin (Var (var "v1"), Add, Bin (Const (cst "c1"), Mul, Int 2))) in
  check_sset "free e1 is {v1, c1}" (free e1) [ "v1"; "c1" ];

  (* Thesis example: p1 = (v2 > c2) && not false *)
  let p1 = P (Log (Rel (Var (var "v2"), Gt, Const (cst "c2")), And, Not (Bool false))) in
  check_sset "free p1 is {v2, c2}" (free p1) [ "v2"; "c2" ];

  (* Duplicate identifiers collapse into a set *)
  let p2 =
    P (Log (Rel (Var (var "x"), Lt, Var (var "x")),
            Or,
            Rel (Var (var "x"), Eq, Const (cst "k"))))
  in
  check_sset "free deduplicates repeated identifiers" (free p2) [ "x"; "k" ];

  finish ()