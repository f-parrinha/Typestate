(*
 *
 *  Definitions :  The definitions of used to build typestates 
 *
 *)


open Types


(* ============================== Definitions ==============================  *)


(* The start state is the first declared state *)
let start = function
  | Def (s, _) -> s
  | Defs (s, _, _) -> s


(* Definition 4.1.1 *)
let rec def_t t s = match t with
  | Def (s', u) -> if s' = s then Some u else None 
  | Defs (s', u, rest) -> if s' = s then Some u else def_t rest s


(* Definition 4.1.2 *)
let rec bActions_t u = 
  match u with  
  | Some (U_in (In body)) 
  | Some (U_out (Out body)) -> List.fold_left (fun acc b -> ActionSet.add b.a acc) ActionSet.empty body
  | Some (U_mixed (InOut (sin, sout))) 
  | Some (U_mixed (OutIn (sout, sin))) -> ActionSet.union (bActions_t (Some (U_in sin))) (bActions_t (Some (U_out sout)))
  | None -> ActionSet.empty

(* Definition 4.1.3 *)
let actions_t t s = bActions_t (def_t t s)


(* Definition 4.1.5 *)
let attrs_t t a s = 
  let body = 
    match def_t t s with
    | Some(U_in (In b)) | Some (U_out (Out b)) -> b
    | Some (U_mixed (InOut (In sin, Out sout))) | Some(U_mixed (OutIn (Out sout, In sin))) -> sin @ sout
    | None -> []
  in
  List.find_opt (fun b -> b.a = a) body
  |> Option.map (fun b -> (b.a.t, b.l.r, b.l.preAssign, b.l.preds,  b.w, b.postAssign))

let returnType_t t a s = Option.map(fun (t,_,_,_,_,_) -> t)(attrs_t t a s)
let ratio_t t a s = Option.map (fun (_,r,_,_,_,_) -> r) (attrs_t t a s)
let preAssign_t t a s = Option.map (fun (_, _,preAssign,_,_,_) -> preAssign) (attrs_t t a s)
let preds_t t a s = Option.map (fun (_,_,_,preds,_,_) -> preds) (attrs_t t a s)
let dest_t t a s = Option.map (fun (_,_,_,_,w,_) -> w) (attrs_t t a s)
let postAssign_t t a s = Option.map (fun (_,_,_,_,_,postAssign) -> postAssign) (attrs_t t a s)
    

(* Definition 4.1.6 *)
let ratios_t t s = ActionSet.elements (actions_t t s) 
|> List.filter_map (fun a -> 
  match ratio_t t a s with
  | Some(Ratio r) -> Some r
  | _ -> None)


(* Definition 4.1.7 *)
let decisions_t t a s = 
  match dest_t t a s with
  | Some(Decision (_ :: _ as decisions)) -> LabelsSet.of_list (List.map (fun (o, _) -> Some o) decisions)
  | _  -> LabelsSet.singleton None


(* Definition 4.1.8 *) 
let enumLabels_t  = function
  | Enum (_ :: _ as ls) -> LabelsSet.of_list (List.map (fun l -> Some(DecisionLabel l)) ls)
  | Boolean -> LabelsSet.of_list [ Some (DecisionLabel "true"); Some (DecisionLabel "false") ]  
  | _ ->  LabelsSet.singleton None                                  


(* Definition 4.1.9 *)
let rec free = function
  | E (Int _) | P (Bool _) -> SSet.empty
  | E (Var (VarName v))  -> SSet.singleton v
  | E (Const (ConstName c)) -> SSet.singleton c
  | P (Not p) -> free (P p)
  | E (Bin (e1, _, e2)) | P (Rel (e1, _, e2)) -> SSet.union (free (E e1)) (free (E e2))
  | P(Log (e1, _, e2)) -> SSet.union (free (P e1)) (free (P e2))


(* Definition 4.1.11 *)
let trs t =
  let rec states_t = function
    | Def (s, _) -> [ s ]
    | Defs (s, _, rest) -> s :: states_t rest
  in
  states_t t
  |> List.concat_map (fun s ->
       ActionSet.elements (actions_t t s)
       |> List.concat_map (fun a ->
            match dest_t t a s with
            | Some (Dest d) -> [ (s, a, None, d) ]
            | Some (Decision ds) -> List.map (fun (o, d) -> (s, a, Some o, d)) ds
            | None -> []))


(* Definition 4.1.12 *)
let rec isReach t (s : dest) (v : DecisionSet.t) : bool =
  if s = S (start t) then true
  else if DecisionSet.mem s v then false
  else
    trs t
    |> List.exists (fun (s', _, _, d) ->
         d = s
         && not (DecisionSet.mem (S s') v)
         && isReach t (S s') (DecisionSet.add s v))


(* Definition 4.1.13 *)
let rec isProd t (s : dest) (v : DecisionSet.t) : bool =
  if s = End then true
  else if DecisionSet.mem s v then false
  else
    trs t
    |> List.exists (fun (s0, _, _, s') ->
         S s0 = s
         && not (DecisionSet.mem s' v)
         && isProd t s' (DecisionSet.add s v))