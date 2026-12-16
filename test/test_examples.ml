(*
 *
 *  Examples : Contains examples for testing, including those from the thesis.
 *
 *)


open Test_utils
open Typestate.Types
open Typestate.Definitions


(* Alternating Bit Protocol - Sender (Section 3.1, Fig 3.3) *)
let abp_sender =
  Defs (st "S0", U_out (Out [ dest_br ~r:(ratio 1.0) "msg" (S (st "S1")) ]),
  Def  (st "S1", U_mixed (InOut (
    In  [ dest_br "ack" (S (st "S0")) ],
    Out [ dest_br ~r:(ratio 1.0) "msg" (S (st "S1")) ]
  ))))

(* Alternating Bit Protocol - Receiver (Section 3.1, Fig 3.3) *)
let abp_receiver =
  Defs (st "R0", U_in (In [ dest_br "msg" (S (st "R1")) ]),
  Def  (st "R1", U_mixed (OutIn (
    Out [ dest_br ~r:(ratio 0.5) "ack" (S (st "R1")) ],
    In  [ dest_br ~r:(ratio 0.5) "msg" (S (st "R1")) ]
  ))))

(* Bit Vote Protocol - Leader (Section 3.2, Fig 3.7) *)
let bitvote_leader =
  Defs (st "L0", U_out (Out [
    dest_br "vreq" ~pre:[ key "A2" ] (S (st "L1"))
  ]),
  Defs (st "L1", U_mixed (OutIn (
    Out [ dest_br ~r:(ratio 0.5) "vreq" ~pre:[ key "A2" ] ~preds:[ key "P2" ]
            ~post:[ key "A3"; key "A4" ] (S (st "L2")) ],
    In  [ dest_br ~r:(ratio 0.5) "vack" ~pre:[ key "A1" ] ~preds:[ key "P1" ]
            ~post:[ key "A3"; key "A4" ] (S (st "L2")) ]
  )),
  Def  (st "L2", U_out (Out [
    dest_br "vwb" (S (st "L1"))
  ]))))

(* Authentication Protocol - Server (Section 4.1.1, Fig 4.1) *)
let auth_server =
  Defs (st "Unauth", U_in (In [
    dec_br ~t:(Other "Res") "login" [ ("success", S (st "Auth"));
                                     ("failure", S (st "Unauth")) ]
  ]),
  Def  (st "Auth", U_in (In [
    dest_br "logoff" (S (st "Unauth"))
  ])))

(* Duplicate state definition (first wins in def_t) *)
let duplicated_states =
  Defs (st "S0", U_in (In [ dest_br "first_act" End ]),
  Defs (st "S0", U_in (In [ dest_br "second_act" End ]),
  Def  (st "S1", U_in (In []))))

(* Figure 4.3 graph fixture *)
let fig43 =
  Defs (st "S0", U_in (In [ dest_br "a0" (S (st "S1")) ]),
  Defs (st "S1", U_in (In [ dest_br "a1" (S (st "S2"));
                            dest_br "a4" (S (st "S3"));
                            dest_br "a5" (S (st "S6")) ]),
  Defs (st "S2", U_in (In [ dest_br "a3" End ]),
  Defs (st "S3", U_in (In []),
  Defs (st "S4", U_in (In [ dest_br "a3" (S (st "S2")) ]),
  Def  (st "S6", U_in (In [])))))))

(* Cycle with no terminal state *)
let non_prod_cycle =
  Defs (st "A", U_out (Out [ dest_br "go" (S (st "B")) ]),
  Def  (st "B", U_out (Out [ dest_br "back" (S (st "A")) ])))