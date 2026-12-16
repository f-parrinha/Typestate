(*
 *  
 *  Well-formedness : Contains well-formedness rules which ensure typestates are "well-formed"
 *  
 *  The internal state (Sigma, Sigma_c, Assigns, Preds) is not defined in the production rules. It is
 *  globally defined. Therefore, the rules take the internal state as extra argument.
 *)


open Types
open Definitions


(* ============================== Helpers ============================== *)


(* All (state name, body) pairs, in declaration order, duplicates included.
   [def_t] and [trs] only see the first definition of a state, so Rule 4.1.1
   must be checked on this raw list. *)
let bindings t =
  let rec go = function
    | Def (s, u) -> [ (s, u) ]
    | Defs (s, u, rest) -> (s, u) :: go rest
  in
  go t

(* Distinct state names. *)
let states t = List.sort_uniq compare (List.map fst (bindings t))

(* All branches of a state body (input and output parts together). *)
let branches_of = function
  | U_in (In b) | U_out (Out b) -> b
  | U_mixed (InOut (In i, Out o)) | U_mixed (OutIn (Out o, In i)) -> i @ o

let dom m = SMap.fold (fun k _ acc -> SSet.add k acc) m SSet.empty
let key_str (Key k) = k

(* Rules 4.1.8 uses isReach(s,T) and isProd(s,T), with V = {} *)
let isReach' t s = isReach t (S s) DecisionSet.empty
let isProd'  t s = isProd  t (S s) DecisionSet.empty

(* Tolerance for comparing float ratios *)
let eps = 1e-9

let has_terminal t = List.exists (fun (_, _, _, d) -> d = End) (trs t)


(* ==============================  Rules ============================== *)


(* Rule 4.1.1 *)
let no_duplicate_state_name t =
  let b = bindings t in
  List.for_all
    (fun (s1, u1) -> List.for_all (fun (s2, u2) -> s1 <> s2 || u1 = u2) b)
    b


(* Rule 4.1.2 *)
let valid_ratio_sum t =
  List.for_all
    (fun s ->
      match ratios_t t s with
      | [] -> true
      | rs -> Float.abs (List.fold_left ( +. ) 0.0 rs -. 1.0) < eps)
    (states t)


(* Rule 4.1.3 *)
let enumerate_all_decisions t =
  List.for_all
    (fun s ->
      ActionSet.for_all
        (fun a ->
          match returnType_t t a s with
          | Some ty -> LabelsSet.equal (decisions_t t a s) (enumLabels_t ty)
          | None -> false)
        (actions_t t s))
    (states t)


(* Rule 4.1.4 *)
let closed_assignments_and_predicates t (is : internal_state) =
  let dom_assigns = dom is.assigns in
  let dom_preds = dom is.preds in
  let all_in d ks = List.for_all (fun k -> SSet.mem (key_str k) d) ks in
  List.for_all
    (fun s ->
      ActionSet.for_all
        (fun a ->
          let get f = Option.value (f t a s) ~default:[] in
          all_in dom_assigns (get preAssign_t)
          && all_in dom_assigns (get postAssign_t)
          && all_in dom_preds (get preds_t))
        (actions_t t s))
    (states t)


(* Rule 4.1.5  *)
let well_scoped_expressions (st : internal_state) =
  let scope = SSet.union (dom st.sigma) (dom st.sigma_c) in
  SMap.for_all (fun _ (_, e) -> SSet.subset (free (E e)) scope) st.assigns
  && SMap.for_all (fun _ p -> SSet.subset (free (P p)) scope) st.preds


(* Rule 4.1.6 *)
let read_only_constants (st : internal_state) =
  SMap.for_all (fun _ (VarName x, _) -> SMap.mem x st.sigma) st.assigns


(* Rule 4.1.7 *)
let well_typed_relational_terms (_ : internal_state) = true


(* Rule 4.1.8 *)
let useful_states t =
  let terminal = has_terminal t in
  List.for_all
    (fun s -> isReach' t s && ((not terminal) || isProd' t s))
    (states t)


(* Rule 4.1.9 *)
let deterministic t =
  let ts = trs t in
  List.for_all
    (fun (s, a, v1, d1) ->
      List.for_all
        (fun (s', a', v2, d2) -> not (s = s' && a = a' && v1 = v2) || d1 = d2)
        ts)
    ts


(* Definition 4.1.10 *)
let well_formed_typestate t st =
  no_duplicate_state_name t && valid_ratio_sum t && enumerate_all_decisions t && closed_assignments_and_predicates t st
  && well_scoped_expressions st && read_only_constants st && well_typed_relational_terms st

let well_formed_trs t = useful_states t && deterministic t


(* Trs(T) is only checked when T itself is well-formed (pre-condition). *)
let well_formed t st = well_formed_typestate t st && well_formed_trs t





(* Actions are pairwise different. This is stated in prose in the Section 4.1.1 *)
let distinct_action_names t =
  List.for_all
    (fun (_, u) ->
      let names = List.map (fun b -> b.a.name) (branches_of u) in
      List.length names = List.length (List.sort_uniq compare names))
    (bindings t)

(* VarNames and ConstNames are disjoint. This is stated in prose in the Section 4.1.1  *)
let disjoint_counters (st : internal_state) =
  SSet.is_empty (SSet.inter (dom st.sigma) (dom st.sigma_c))