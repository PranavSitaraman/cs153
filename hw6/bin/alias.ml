(** Alias Analysis *)

open Ll
open Datastructures

(* The lattice of abstract pointers ----------------------------------------- *)
module SymPtr =
  struct
    type t = MayAlias           (* uid names a pointer that may be aliased *)
           | Unique             (* uid is the unique name for a pointer *)
           | UndefAlias         (* uid is not in scope or not a pointer *)

    let compare : t -> t -> int = Stdlib.compare

    let to_string = function
      | MayAlias -> "MayAlias"
      | Unique -> "Unique"
      | UndefAlias -> "UndefAlias"

  end

(* The analysis computes, at each program point, which UIDs in scope are a unique name
   for a stack slot and which may have aliases *)
type fact = SymPtr.t UidM.t

(* flow function across Ll instructions ------------------------------------- *)
(* TASK: complete the flow function for alias analysis. 

   - After an alloca, the defined UID is the unique name for a stack slot
   - A pointer returned by a load, call, bitcast, or GEP may be aliased
   - A pointer passed as an argument to a call, bitcast, GEP, or store
     (as the value being stored) may be aliased
   - Other instructions do not define pointers

 *)
let insn_flow ((u,i):uid * insn) (d:fact) : fact =
  let ptr_can_alias ty op m =
    match ty, op with
    | Ptr _, Id id -> UidM.add id SymPtr.MayAlias m
    | _ -> m
  in
  
  (* Mark escaping pointers *)
  let d = match i with
    | Store (t, src, _) -> ptr_can_alias t src d
    | Call (_, _, args) -> List.fold_left (fun m (t, op) -> ptr_can_alias t op m) d args
    | Bitcast (t, op, _) -> ptr_can_alias t op d
    | Gep (t, op, _) -> ptr_can_alias t op d
    | _ -> d
  in

  (* Define result alias status *)
  (* Load(t, op) returns dereferenced type, can alias only if dereference is itself a pointer *)
  match i with
  | Alloca _ -> UidM.add u SymPtr.Unique d
  | Load (Ptr (Ptr _), _) -> UidM.add u SymPtr.MayAlias d
  | Load _ -> d
  | Call (Ptr _, _, _) -> UidM.add u SymPtr.MayAlias d
  | Bitcast (_, _, Ptr _) -> UidM.add u SymPtr.MayAlias d
  | Gep _ -> UidM.add u SymPtr.MayAlias d
  | _ -> d

(* The flow function across terminators is trivial: they never change alias info *)
let terminator_flow t (d:fact) : fact = d

(* module for instantiating the generic framework --------------------------- *)
module Fact =
  struct
    type t = fact
    let forwards = true

    let insn_flow = insn_flow
    let terminator_flow = terminator_flow
    
    (* UndefAlias is logically the same as not having a mapping in the fact. To
       compare dataflow facts, we first remove all of these *)
    let normalize : fact -> fact = 
      UidM.filter (fun _ v -> v != SymPtr.UndefAlias)

    let compare (d:fact) (e:fact) : int = 
      UidM.compare SymPtr.compare (normalize d) (normalize e)

    let to_string : fact -> string =
      UidM.to_string (fun _ v -> SymPtr.to_string v)

    (* TASK: complete the "combine" operation for alias analysis.

       The alias analysis should take the meet over predecessors to compute the
       flow into a node. You may find the UidM.merge function useful.

       It may be useful to define a helper function that knows how to take the
       meet of two SymPtr.t facts.
    *)
    let combine (ds:fact list) : fact =
      let meet_symptr s1 s2 =
        match s1, s2 with
        | SymPtr.Unique, SymPtr.Unique -> SymPtr.Unique
        | SymPtr.MayAlias, _ | _, SymPtr.MayAlias -> SymPtr.MayAlias
        | SymPtr.UndefAlias, s | s, SymPtr.UndefAlias -> s
      in
      let merge_facts m1 m2 =
        UidM.merge (fun _ v1 v2 ->
          match v1, v2 with
          | Some s1, Some s2 -> Some (meet_symptr s1 s2)
          | Some s, None | None, Some s -> Some s
          | None, None -> None
        ) m1 m2
      in
      List.fold_left merge_facts UidM.empty ds
  end

(* instantiate the general framework ---------------------------------------- *)
module Graph = Cfg.AsGraph (Fact)
module Solver = Solver.Make (Fact) (Graph)

(* expose a top-level analysis operation ------------------------------------ *)
let analyze (g:Cfg.t) : Graph.t =
  (* the analysis starts with every node set to bottom (the map of every uid 
     in the function to UndefAlias *)
  let init l = UidM.empty in

  (* the flow into the entry node should indicate that any pointer parameter 
     to the function may be aliased *)
  let alias_in = 
    List.fold_right 
      (fun (u,t) -> match t with
                    | Ptr _ -> UidM.add u SymPtr.MayAlias
                    | _ -> fun m -> m) 
      g.Cfg.args UidM.empty 
  in
  let fg = Graph.of_cfg init alias_in g in
  Solver.solve fg

