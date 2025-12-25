open Ll
open Datastructures

(* The lattice of symbolic constants ---------------------------------------- *)
module SymConst =
  struct
    type t = NonConst           (* Uid may take on multiple values at runtime *)
           | Const of int64     (* Uid will always evaluate to const i64 or i1 *)
           | UndefConst         (* Uid is not defined at the point *)

    let compare (a:t) (b:t) =
      match a, b with
      | (Const i, Const j) -> Int64.compare i j
      | (NonConst, NonConst) | (UndefConst, UndefConst) -> 0
      | (NonConst, _) | (_, UndefConst) -> 1
      | (UndefConst, _) | (_, NonConst) -> -1

    let to_string : t -> string = function
      | NonConst -> "NonConst"
      | Const i -> Printf.sprintf "Const (%LdL)" i
      | UndefConst -> "UndefConst"

    
  end

(* The analysis computes, at each program point, which UIDs in scope will evaluate 
   to integer constants *)
type fact = SymConst.t UidM.t



(* flow function across Ll instructions ------------------------------------- *)
(* - Uid of a binop or icmp with const arguments is constant-out with
     result that is computed statically (see the Int64 module)
   - Uid of a binop or icmp with an UndefConst argument is UndefConst-out
   - Uid of a binop or icmp with an NonConst argument is NonConst-out
   - Uid of stores and void calls are UndefConst-out
   - Uid of all other instructions are NonConst-out
 *)
let insn_flow (u,i:uid * insn) (d:fact) : fact =
  let lookup = function
    | Ll.Const c -> SymConst.Const c
    | Ll.Id id -> UidM.find_or SymConst.UndefConst d id
    | _ -> SymConst.NonConst
  in
  
  let eval_binop bop v1 v2 =
    match bop, v1, v2 with
    (* Static evaluation *)
    | _, SymConst.Const c1, SymConst.Const c2 ->
        (try
          let result = match bop with
            | Add -> Int64.add c1 c2
            | Sub -> Int64.sub c1 c2
            | Mul -> Int64.mul c1 c2
            | Shl -> Int64.shift_left c1 (Int64.to_int c2)
            | Lshr -> Int64.shift_right_logical c1 (Int64.to_int c2)
            | Ashr -> Int64.shift_right c1 (Int64.to_int c2)
            | And -> Int64.logand c1 c2
            | Or -> Int64.logor c1 c2
            | Xor -> Int64.logxor c1 c2
          in SymConst.Const result
        with _ -> SymConst.NonConst)
    | _, SymConst.UndefConst, _ | _, _, SymConst.UndefConst -> SymConst.UndefConst
    | _, SymConst.NonConst, _ | _, _, SymConst.NonConst -> SymConst.NonConst
  in

  let eval_icmp cnd v1 v2 =
    match v1, v2 with
    | SymConst.Const c1, SymConst.Const c2 ->
        let result = match cnd with
          | Eq  -> c1 = c2
          | Ne  -> c1 <> c2
          | Slt -> c1 < c2
          | Sle -> c1 <= c2
          | Sgt -> c1 > c2
          | Sge -> c1 >= c2
        in SymConst.Const (if result then 1L else 0L)
    | SymConst.UndefConst, _ | _, SymConst.UndefConst -> SymConst.UndefConst
    | SymConst.NonConst, _ | _, SymConst.NonConst -> SymConst.NonConst
  in

  let result = match i with
    | Binop (bop, _, o1, o2) -> eval_binop bop (lookup o1) (lookup o2)
    | Icmp (cnd, _, o1, o2)  -> eval_icmp cnd (lookup o1) (lookup o2)
    | Store _ | Call (Void, _, _) -> SymConst.UndefConst  (* No value *)
    | _ -> SymConst.NonConst  (* Assume other insns are not constant *)
  in
  UidM.add u result d

(* The flow function across terminators is trivial: they never change const info *)
let terminator_flow (t:terminator) (d:fact) : fact = d

(* module for instantiating the generic framework --------------------------- *)
module Fact =
  struct
    type t = fact
    let forwards = true

    let insn_flow = insn_flow
    let terminator_flow = terminator_flow
    
    let normalize : fact -> fact = 
      UidM.filter (fun _ v -> v != SymConst.UndefConst)

    let compare (d:fact) (e:fact) : int  = 
      UidM.compare SymConst.compare (normalize d) (normalize e)

    let to_string : fact -> string =
      UidM.to_string (fun _ v -> SymConst.to_string v)

    (* The constprop analysis should take the meet over predecessors to compute the
       flow into a node. You may find the UidM.merge function useful *)
    let combine (ds:fact list) : fact = 
      let merge_facts m1 m2 =
        let merge_fact _ v1 v2 =
          match v1, v2 with
          | Some (SymConst.Const c1), Some (SymConst.Const c2) ->
              if c1 = c2 then Some (SymConst.Const c1) else Some SymConst.NonConst
          | Some SymConst.NonConst, _ | _, Some SymConst.NonConst -> Some SymConst.NonConst
          | Some SymConst.UndefConst, x | x, Some SymConst.UndefConst -> x
          | Some x, None | None, Some x -> Some x  (* None = UndefConst *)
          | None, None -> None
        in
        UidM.merge merge_fact m1 m2
      in
      List.fold_left merge_facts UidM.empty ds
  end

(* instantiate the general framework ---------------------------------------- *)
module Graph = Cfg.AsGraph (Fact)
module Solver = Solver.Make (Fact) (Graph)

(* expose a top-level analysis operation ------------------------------------ *)
let analyze (g:Cfg.t) : Graph.t =
  (* the analysis starts with every node set to bottom (the map of every uid 
     in the function to UndefConst *)
  let init l = UidM.empty in

  (* the flow into the entry node should indicate that any parameter to the
     function is not a constant *)
  let cp_in = List.fold_right 
    (fun (u,_) -> UidM.add u SymConst.NonConst)
    g.Cfg.args UidM.empty 
  in
  let fg = Graph.of_cfg init cp_in g in
  Solver.solve fg


(* run constant propagation on a cfg given analysis results ----------------- *)
(* HINT: your cp_block implementation will probably rely on several helper 
   functions.                                                                 *)
let run (cg:Graph.t) (cfg:Cfg.t) : Cfg.t =
  let open SymConst in
  

  let cp_block (l:Ll.lbl) (cfg:Cfg.t) : Cfg.t =
    let b = Cfg.block cfg l in
    let cb = Graph.uid_out cg l in
    let replace_op u op =
      match op with
      | Ll.Id id -> 
          (match UidM.find_or UndefConst (cb u) id with
           | Const c -> Ll.Const c
           | _ -> op)
      | _ -> op
    in
    let replace_insn (u, i) =
      let j = match i with
        | Alloca _ as i -> i
        | Binop (bop, t, o1, o2) -> Binop (bop, t, replace_op u o1, replace_op u o2)
        | Bitcast (t1, o, t2) -> Bitcast (t1, replace_op u o, t2)
        | Call (t, o, args) -> Call (t, replace_op u o, List.map (fun (t, o) -> t, replace_op u o) args)
        | Gep (t, o, os) -> Gep (t, replace_op u o, List.map (replace_op u) os)
        | Icmp (cnd, t, o1, o2) -> Icmp (cnd, t, replace_op u o1, replace_op u o2)
        | Load (t, o) -> Load (t, replace_op u o)
        | Store (t, o1, o2) -> Store (t, replace_op u o1, replace_op u o2)
      in
      (u, j)
    in
    let replace_term (u, t) =
      let t' = match t with
        | Br _ -> t  (* Unconditional *)
        | Cbr (o, l1, l2) -> Cbr (replace_op u o, l1, l2)
        | Ret (_, None) -> t  (* No op *)
        | Ret (ty, Some o) -> Ret (ty, Some (replace_op u o))
      in
      (u, t')
    in
    Cfg.add_block l { insns = List.map replace_insn b.insns; term = replace_term b.term } cfg
  in

  LblS.fold cp_block (Cfg.nodes cfg) cfg
