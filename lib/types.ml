(*
 *
 *  Types : Defines meta-variables and production rules. Essential types.
 *
 *)

module SSet = Set.Make(String)
module SMap = Map.Make(String)


(* ============================== Meta-Variables / Default types ==============================  *)


type state_name     = StateName of string
type action_name    = ActionName of string
type decision_label = DecisionLabel of string                 (* Decision label (i.e., 'o' in <o1:s1, o2:s2, ...>) *)
type var_name       = VarName of string                       (* VarName \in VarNames *)
type const_name     = ConstName of string                     (* ConstName \in ConstNames *)
type key            = Key of string                           (* name in dom(Assigns) and dom(Preds) *)
type typ = Enum of string list | Boolean | Other of string    (* possible types *)
type r = Eps | Ratio of float                                 (* ratio *)
let ratio x = 
  if x >= 0.0 && x <= 1.0 then Ratio x
  else invalid_arg "Ratios must be in [0;1]" 


type action = { 
  name: action_name; 
  return: typ; 
  params: typ list 
} 

(* 
 * TODO: We use a lot of "end" in the thesis. It would be interesting to state that end is a name 
 *  for a terminal state, represented as a state with no outgoing transitions.
 *)
type dest = End | S of state_name

(* Operators *)
type bin_op = Add | Sub | Mul | Div
type rel_op = Lt | Le | Eq | Ne | Ge | Gt
type log_op = And | Or

(* Expressions *)
(* TODO: Define diff kinds of expressions for arithmetic and predicates *)
type expr =
  | Int   of int
  | Var   of var_name
  | Const of const_name
  | Bin   of expr * bin_op * expr
type pred =
  | Bool of bool
  | Not  of pred
  | Log  of pred * log_op * pred
  | Rel  of expr * rel_op * expr
type term = E of expr | P of pred


type internal_state = {
  sigma: int SMap.t;
  sigma_c: int SMap.t;
  assigns: (var_name * expr) SMap.t;  (* (var_name * expr) because assignments are of the form "v <- expr" *)
  preds: pred SMap.t;
}

module ActionSet = Set.Make(struct
  type t = action
  let compare = compare               (* Std compare because an "action" contains the whole signature *)
end)
module LabelsSet = Set.Make(struct
  type t = decision_label option
  let compare = Option.compare compare 
end)
module DecisionSet = Set.Make (struct
  type t = dest
  let compare = compare
end)




(* ============================== Production rules ==============================  *)


type l = { r : r; preAssign : key list; preds : key list; }
type w = Dest of dest | Decision of (decision_label * dest) list

(* A single "a[r;A;P]:wA'"*)
type branch = { a : action; l : l; w : w; postAssign : key list }   

type sin  = In of branch list
type sout = Out of branch list
type c = InOut of sin * sout | OutIn of sout * sin
type u = U_in of sin | U_out of sout | U_mixed of c 
type t = Def of state_name * u | Defs of state_name * u * t
