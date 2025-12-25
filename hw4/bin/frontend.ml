open Ll
open Llutil
open Ast

(* This file is where much of the work of the project will be carried out. 
   Follow the instructions on the project web site, but first skim through
   this file to see what it contains.   
*)


(* instruction streams ------------------------------------------------------ *)

(* As in the Simple compiler demonstrated in lecture, we'll be working with a
   flattened representation of LLVMlite programs to make emitting code
   easier. This version additionally makes it possible to emit elements that
   will be gathered up and "hoisted" to specific parts of the constructed CFG

   - G of gid * Ll.gdecl: allows you to output global definitions in the middle
     of the instruction stream. You will find this useful for compiling string
     literals

   - E of uid * insn: allows you to emit an instruction that will be moved up
     to the entry block of the current function. This will be useful for 
     compiling local variable declarations
*)

type elt = 
  | L of Ll.lbl             (* block labels *)
  | I of uid * Ll.insn      (* instruction *)
  | T of Ll.terminator      (* block terminators *)
  | G of gid * Ll.gdecl     (* hoisted globals (usually strings) *)
  | E of uid * Ll.insn      (* hoisted entry block instructions *)

(* The type of streams of LLVMLite instructions. Note that to improve performance,
 * we will emit the instructions in reverse order. That is, the LLVMLite code:
 *     %1 = mul i64 2, 2
 *     %2 = add i64 1, %1
 *     br label %l1
 * would be constructed as a stream as follows:
 *         I ("1", Binop (Mul, I64, Const 2L, Const 2L))
 *     >:: I ("2", Binop (Add, I64, Const 1L, Id "1"))
 *     >:: T (Br "l1")
 *)
type stream = elt list
let ( >@ ) x y = y @ x
let ( >:: ) x y = y :: x
let lift : (uid * insn) list -> stream = List.rev_map (fun (x,i) -> I (x,i))

(* Build a CFG and collection of global variable definitions from a stream *)
let cfg_of_stream (code:stream) : Ll.cfg * (Ll.gid * Ll.gdecl) list  =
    let gs, einsns, insns, term_opt, blks = List.fold_left
      (fun (gs, einsns, insns, term_opt, blks) e ->
        match e with
        | L l ->
           begin match term_opt with
           | None -> 
              if (List.length insns) = 0 then (gs, einsns, [], None, blks)
              else failwith @@ Printf.sprintf "build_cfg: block labeled %s has\
                                               no terminator" l
           | Some term ->
              (gs, einsns, [], None, (l, {insns; term})::blks)
           end
        | T t  -> (gs, einsns, [], Some (Llutil.Parsing.gensym "tmn", t), blks)
        | I (uid,insn)  -> (gs, einsns, (uid,insn)::insns, term_opt, blks)
        | G (gid,gdecl) ->  ((gid,gdecl)::gs, einsns, insns, term_opt, blks)
        | E (uid,i) -> (gs, (uid, i)::einsns, insns, term_opt, blks)
      ) ([], [], [], None, []) code
    in
    match term_opt with
    | None -> failwith "build_cfg: entry block has no terminator" 
    | Some term -> 
       let insns = einsns @ insns in
       ({insns; term}, blks), gs


(* compilation contexts ----------------------------------------------------- *)

(* To compile OAT variables, we maintain a mapping of source identifiers to the
   corresponding LLVMlite operands. Bindings are added for global OAT variables
   and local variables that are in scope. *)

module Ctxt = struct

  type t = (Ast.id * (Ll.ty * Ll.operand)) list
  let empty = []

  (* Add a binding to the context *)
  let add (c:t) (id:id) (bnd:Ll.ty * Ll.operand) : t = (id,bnd)::c

  (* Lookup a binding in the context *)
  let lookup (id:Ast.id) (c:t) : Ll.ty * Ll.operand =
    try 
      List.assoc id c
    with
    | Not_found -> failwith @@ Printf.sprintf "ERROR: identifier %s not found in context." id

  (* Lookup a function, fail otherwise *)
  let lookup_function (id:Ast.id) (c:t) : Ll.ty * Ll.operand =
    match List.assoc id c with
    | Ptr (Fun (args, ret)), g -> Ptr (Fun (args, ret)), g
    | _ -> failwith @@ id ^ " not bound to a function"

  let lookup_function_option (id:Ast.id) (c:t) : (Ll.ty * Ll.operand) option =
    try Some (lookup_function id c) with _ -> None
  
end

(* compiling OAT types ------------------------------------------------------ *)

(* The mapping of source types onto LLVMlite is straightforward. Booleans and ints
   are represented as the corresponding integer types. OAT strings are
   pointers to bytes (I8). Arrays are the most interesting type: they are
   represented as pointers to structs where the first component is the number
   of elements in the following array.

   The trickiest part of this project will be satisfying LLVM's rudimentary type
   system. Recall that global arrays in LLVMlite need to be declared with their
   length in the type to statically allocate the right amount of memory. The 
   global strings and arrays you emit will therefore have a more specific type
   annotation than the output of cmp_rty. You will have to carefully bitcast
   gids to satisfy the LLVM type checker.
*)

let rec cmp_ty : Ast.ty -> Ll.ty = function
  | Ast.TBool  -> I1
  | Ast.TInt   -> I64
  | Ast.TRef r -> Ptr (cmp_rty r)

and cmp_rty : Ast.rty -> Ll.ty = function
  | Ast.RString  -> I8
  | Ast.RArray u -> Struct [I64; Array(0, cmp_ty u)]
  | Ast.RFun (ts, t) -> 
      let args, ret = cmp_fty (ts, t) in
      Fun (args, ret)

and cmp_ret_ty : Ast.ret_ty -> Ll.ty = function
  | Ast.RetVoid  -> Void
  | Ast.RetVal t -> cmp_ty t

and cmp_fty (ts, r) : Ll.fty =
  List.map cmp_ty ts, cmp_ret_ty r


let typ_of_binop : Ast.binop -> Ast.ty * Ast.ty * Ast.ty = function
  | Add | Mul | Sub | Shl | Shr | Sar | IAnd | IOr -> (TInt, TInt, TInt)
  | Eq | Neq | Lt | Lte | Gt | Gte -> (TInt, TInt, TBool)
  | And | Or -> (TBool, TBool, TBool)

let typ_of_unop : Ast.unop -> Ast.ty * Ast.ty = function
  | Neg | Bitnot -> (TInt, TInt)
  | Lognot       -> (TBool, TBool)

(* Compiler Invariants

   The LLVM IR type of a variable (whether global or local) that stores an Oat
   array value (or any other reference type, like "string") will always be a
   double pointer.  In general, any Oat variable of Oat-type t will be
   represented by an LLVM IR value of type Ptr (cmp_ty t).  So the Oat variable
   x : int will be represented by an LLVM IR value of type i64*, y : string will
   be represented by a value of type i8**, and arr : int[] will be represented
   by a value of type {i64, [0 x i64]}**.  Whether the LLVM IR type is a
   "single" or "double" pointer depends on whether t is a reference type.

   We can think of the compiler as paying careful attention to whether a piece
   of Oat syntax denotes the "value" of an expression or a pointer to the
   "storage space associated with it".  This is the distinction between an
   "expression" and the "left-hand-side" of an assignment statement.  Compiling
   an Oat variable identifier as an expression ("value") does the load, so
   cmp_exp called on an Oat variable of type t returns (code that) generates a
   LLVM IR value of type cmp_ty t.  Compiling an identifier as a left-hand-side
   does not do the load, so cmp_lhs called on an Oat variable of type t returns
   and operand of type (cmp_ty t)*.  Extending these invariants to account for
   array accesses: the assignment e1[e2] = e3; treats e1[e2] as a
   left-hand-side, so we compile it as follows: compile e1 as an expression to
   obtain an array value (which is of pointer of type {i64, [0 x s]}* ).
   compile e2 as an expression to obtain an operand of type i64, generate code
   that uses getelementptr to compute the offset from the array value, which is
   a pointer to the "storage space associated with e1[e2]".

   On the other hand, compiling e1[e2] as an expression (to obtain the value of
   the array), we can simply compile e1[e2] as a left-hand-side and then do the
   load.  So cmp_exp and cmp_lhs are mutually recursive.  Compiling the
   "inclusion" of an lhs as an expression (the Lhs constructor) generates the
   load.

 
   Consider globals7.oat (in hw4programs)

   /--------------- globals7.oat ------------------ 
   global arr = int[] null;

   int foo() { 
     var x = new int[3]; 
     arr = x; 
     x[2] = 3; 
     return arr[2]; 
   }
   /------------------------------------------------

   The translation (given by cmp_ty) of the type int[] is {i64, [0 x i64]}* so
   the corresponding LLVM IR declaration will look like:

   @arr = global { i64, [0 x i64] }* null

   This means that the type of the LLVM IR identifier @arr is {i64, [0 x i64]}**
   which is consistent with the type of a locally-declared array variable.

   The local variable x would be allocated and initialized by (something like)
   the following code snippet.  Here %_x7 is the LLVM IR uid containing the
   pointer to the "storage space" for the Oat variable x.

   %_x7 = alloca { i64, [0 x i64] }*                              ;; (1)
   %_raw_array5 = call i64*  @oat_alloc_array(i64 3)              ;; (2)
   %_array6 = bitcast i64* %_raw_array5 to { i64, [0 x i64] }*    ;; (3)
   store { i64, [0 x i64]}* %_array6, { i64, [0 x i64] }** %_x7   ;; (4)

   (1) note that alloca uses cmp_ty (int[]) to find the type, so %_x7 has 
       the same type as @arr 

   (2) @oat_alloc_array allocates len+1 i64's 

   (3) we have to bitcast the result of @oat_alloc_array so we can store it
        in %_x7 

   (4) stores the resulting array value (itself a pointer) into %_x7 

  The assignment arr = x; gets compiled to (something like):

  %_x8 = load { i64, [0 x i64] }*, { i64, [0 x i64] }** %_x7     ;; (5)
  store {i64, [0 x i64] }* %_x8, { i64, [0 x i64] }** @arr       ;; (6)

  (5) load the array value (a pointer) that is stored in the address pointed 
      to by %_x7 

  (6) store the array value (a pointer) into @arr 

  The assignment x[2] = 3; gets compiled to (something like):

  %_x9 = load { i64, [0 x i64] }*, { i64, [0 x i64] }** %_x7      ;; (7)
  %_index_ptr11 = getelementptr { i64, [0 x  i64] }, 
                  { i64, [0 x i64] }* %_x9, i32 0, i32 1, i32 2   ;; (8)
  store i64 3, i64* %_index_ptr11                                 ;; (9)

  (7) as above, load the array value that is stored %_x7 

  (8) calculate the offset from the array using GEP

  (9) store 3 into the array

  Finally, return arr[2]; gets compiled to (something like) the following.
  Note that the way arr is treated is identical to x.  (Once we set up the
  translation, there is no difference between Oat globals and locals, except
  how their storage space is initially allocated.)

  %_arr12 = load { i64, [0 x i64] }*, { i64, [0 x i64] }** @arr    ;; (10)
  %_index_ptr14 = getelementptr { i64, [0 x i64] },                
                 { i64, [0 x i64] }* %_arr12, i32 0, i32 1, i32 2  ;; (11)
  %_index15 = load i64, i64* %_index_ptr14                         ;; (12)
  ret i64 %_index15

  (10) just like for %_x9, load the array value that is stored in @arr 

  (11)  calculate the array index offset

  (12) load the array value at the index 

*)

(* Global initialized arrays:

  There is another wrinkle: to compile global initialized arrays like in the
  globals4.oat, it is helpful to do a bitcast once at the global scope to
  convert the "precise type" required by the LLVM initializer to the actual
  translation type (which sets the array length to 0).  So for globals4.oat,
  the arr global would compile to (something like):

  @arr = global { i64, [0 x i64] }* bitcast 
           ({ i64, [4 x i64] }* @_global_arr5 to { i64, [0 x i64] }* ) 
  @_global_arr5 = global { i64, [4 x i64] } 
                  { i64 4, [4 x i64] [ i64 1, i64 2, i64 3, i64 4 ] }

*) 



(* Some useful helper functions *)

(* Generate a fresh temporary identifier. Since OAT identifiers cannot begin
   with an underscore, these should not clash with any source variables *)
let gensym : string -> string =
  let c = ref 0 in
  fun (s:string) -> incr c; Printf.sprintf "_%s%d" s (!c)

(* Amount of space an Oat type takes when stored in the satck, in bytes.  
   Note that since structured values are manipulated by reference, all
   Oat values take 8 bytes on the stack.
*)
let size_oat_ty (t : Ast.ty) = 8L

(* Generate code to allocate a zero-initialized array of source type TRef
   (RArray t) of the given size. Note "size" is an operand whose value can be
   computed at runtime *)
let oat_alloc_array (t:Ast.ty) (size:Ll.operand) : Ll.ty * operand * stream =
  let ans_id, arr_id = gensym "array", gensym "raw_array" in
  let ans_ty = cmp_ty @@ TRef (RArray t) in
  let arr_ty = Ptr I64 in
  ans_ty, Id ans_id, lift
    [ arr_id, Call(arr_ty, Gid "oat_alloc_array", [I64, size])
    ; ans_id, Bitcast(arr_ty, Id arr_id, ans_ty) ]




(* Compiles an expression exp in context c, outputting the Ll operand that will
   recieve the value of the expression, and the stream of instructions
   implementing the expression. 

   Tips:
   - use the provided cmp_ty function!

   - string literals (CStr s) should be hoisted. You'll need to make sure
     either that the resulting gid has type (Ptr I8), or, if the gid has type
     [n x i8] (where n is the length of the string), convert the gid to a 
     (Ptr I8), e.g., by using getelementptr.

   - use the provided "oat_alloc_array" function to implement literal arrays
   (CArr) and the (NewArr) expressions

   - we have provided the signature for the (mutually recursive) helper
     function cmp_lhs, which should make the Lhs case easy

   - you are encouraged to add additional helper functions, e.g, to for
     compiling Call  
*)
let rec cmp_exp (c:Ctxt.t) (exp:Ast.exp node) : Ll.ty * Ll.operand * stream =
  (* Convert bool (i1) into int (i64) *)
  let bool_to_int (op:operand) (code:stream) : operand * stream =
    let alloc = gensym "alloc" in
    let lbl_true = gensym "lbl_true" in
    let lbl_false = gensym "lbl_false" in
    let merge = gensym "merge" in
    let s1 = gensym "s1" in
    let s0 = gensym "s0" in
    let load = gensym "load" in
    let code =
      (* Append stream elements to execute in order *)
      List.fold_left (fun acc elt -> acc >:: elt) code
        [ E (alloc, Alloca I64);
          T (Cbr (op, lbl_true, lbl_false));
          L lbl_true;
          I (s1, Store (I64, Const 1L, Id alloc));
          T (Br merge);
          L lbl_false;
          I (s0, Store (I64, Const 0L, Id alloc));
          T (Br merge);
          L merge;
          I (load, Load (Ptr I64, Id alloc)) ]
    in
    (Id load, code)
  in
  match exp.elt with
  (* Integer (i64) *)
  | CInt i -> (I64, Const i, [])
  (* String (i8* to global [n x i8]) *)
  | CStr s ->
      let sgid = gensym "sgid" in
      let len = String.length s + 1 in (* null terminator *)
      let arrty = Array (len, I8) in
      let sptr = gensym "sptr" in
      let stream =
        [
          G (sgid, (arrty, GString s));
          I (sptr, Gep (Ptr arrty, Gid sgid, [ Const 0L; Const 0L ]));
        ]
      in
      (Ptr I8, Id sptr, stream)
  (* Null pointer with type *)
  | CNull rty ->
      let ty = cmp_ty (TRef rty) in
      (ty, Null, [])
  (* Boolean (i1) *)
  | CBool b -> (I1, Const (if b then 1L else 0L), [])
  (* Left-hand-side expression *)
  | Lhs lhs ->
      let pty, op, code = cmp_lhs c lhs in
      let vty =
        match pty with
        | Ptr t -> t
        | _ -> failwith "cmp_exp: expected pointer-type lhs"
      in
      let load = gensym "load" in
      (vty, Id load, code >:: I (load, Load (pty, op)))
  (* Function call expression *)
  | Call (fname, args) ->
      let fty, fop = Ctxt.lookup fname c in
      let rty, _ =
        match fty with
        | Ptr (Fun (args, ret)) -> (ret, args)
        | _ -> failwith "cmp_exp: not a function"
      in
      (* Compile arguments in order *)
      let args_code, args_ops =
        List.fold_left
          (fun (code, ops) arg ->
            let arg_ty, arg_op, arg_code = cmp_exp c arg in
            (code >@ arg_code, ops @ [ (arg_ty, arg_op) ]))
          ([], []) args
      in
      let res = gensym "call_res" in
      let call = I (res, Call (rty, fop, args_ops)) in
      (rty, Id res, args_code >:: call)
  (* Explicitly-initialized array *)
  | CArr (elt_ty, elems) ->
      let llty = cmp_ty elt_ty in
      let len = List.length elems in
      let arr_ty, arr_op, alloc = oat_alloc_array elt_ty (Const (Int64.of_int len)) in
      let _, stream =
        List.fold_left
          (fun (idx, code) elem ->
            let ty, op, elem_code = cmp_exp c elem in
            if ty <> llty then
              failwith "cmp_exp: array element of wrong type";
            let index = gensym "index" in
            let code =
              code >@ elem_code >:: I ( index, Gep ( arr_ty, arr_op,
              [ Const 0L; Const 1L; Const (Int64.of_int idx) ] ) )
              >:: I (gensym "store", Store (llty, op, Id index))
            in
            (idx + 1, code))
          (0, []) elems
      in
      (arr_ty, arr_op, alloc >@ stream)
  (* Default-initialized array *)
  | NewArr (elt_ty, size_exp) ->
      let _, size, code = cmp_exp c size_exp in
      let arr_ty, arr_op, alloc = oat_alloc_array elt_ty size in
      (arr_ty, arr_op, code >@ alloc)
  (* Binary operations *)
  | Bop (bop, e1, e2) ->
      let t1, t2, t = typ_of_binop bop in
      let llt1 = cmp_ty t1 in
      let llt2 = cmp_ty t2 in
      let llt = cmp_ty t in
      let _, op1, code1 = cmp_exp c e1 in
      let _, op2, code2 = cmp_exp c e2 in
      let res = gensym "bop_res" in
      begin match bop with
      | Ast.Add | Ast.Sub | Ast.Mul | Ast.Shl | Ast.Shr | Ast.Sar
      | Ast.IAnd | Ast.IOr ->
          let llbop =
            match bop with
            | Ast.Add -> Ll.Add
            | Ast.Sub -> Ll.Sub
            | Ast.Mul -> Ll.Mul
            | Ast.Shl -> Ll.Shl
            | Ast.Shr -> Ll.Lshr
            | Ast.Sar -> Ll.Ashr
            | Ast.IAnd -> Ll.And
            | Ast.IOr -> Ll.Or
            | _ -> failwith "cmp_exp: unexpected arithmetic operator"
          in
          ( llt, Id res,
            code1 >@ code2 >:: I (res, Binop (llbop, llt1, op1, op2)) )
      | Ast.Eq | Ast.Neq | Ast.Lt | Ast.Lte | Ast.Gt | Ast.Gte ->
          let llcnd =
            match bop with
            | Ast.Eq -> Ll.Eq
            | Ast.Neq -> Ll.Ne
            | Ast.Lt -> Ll.Slt
            | Ast.Lte -> Ll.Sle
            | Ast.Gt -> Ll.Sgt
            | Ast.Gte -> Ll.Sge
            | _ -> failwith "cmp_exp: unexpected comparison operator"
          in
          ( llt, Id res,
            code1 >@ code2 >:: I (res, Icmp (llcnd, llt1, op1, op2)) )
      | Ast.And | Ast.Or ->
          (* Widen and evaluate both operands *)
          let op1_w, code1 = bool_to_int op1 code1 in
          let op2_w, code = bool_to_int op2 (code1 >@ code2) in
          let llbop = if bop = Ast.And then Ll.And else Ll.Or in
          let res_w = gensym "log_res" in
          ( llt, Id res,
            code >:: I (res_w, Binop (llbop, I64, op1_w, op2_w))
            >:: I (res, Icmp (Ne, I64, Id res_w, Const 0L)) )
      end
  (* Unary operations *)
  | Uop (uop, e) ->
      let t1, t = typ_of_unop uop in
      let llt = cmp_ty t in
      let ty1, op1, code1 = cmp_exp c e in
      let res = gensym "uop_res" in
      begin match uop with
      | Neg ->
          let op1_w, code1 =
            if ty1 = I1 then bool_to_int op1 code1 else (op1, code1)
          in
          ( llt, Id res,
            code1 >:: I (res, Binop (Sub, I64, Const 0L, op1_w)) )
      | Lognot ->
          (* Logical not by comparison with zero *)
          ( llt, Id res,
            code1 >:: I (res, Icmp (Eq, ty1, op1, Const 0L)) )
      | Bitnot ->
          (* Bitwise not by XOR with all 1s *)
          ( llt, Id res,
            code1 >:: I (res, Binop (Xor, I64, Const (-1L), op1)) )
      end

(* compiles a left-hand side: produces and intruction stream that
   yields an operand to which a value can be stored (by Assn) or
   from which a value can be loaded (by Lhs).

   Note that function identifiers *do not* correspond to valid left-hand-
   sides.
 *)
and cmp_lhs (c:Ctxt.t) (l:lhs node) : Ll.ty * Ll.operand * stream =
  match l.elt with
  | Id id ->
      let ty, op = Ctxt.lookup id c in
      (ty, op, [])
  | Index (arr, index) ->
      let arr_ty, arr_op, arr_code = cmp_exp c arr in
      let _, indop, indcode = cmp_exp c index in
      let ty =
        match arr_ty with
        | Ptr (Struct [ _; Array (_, t) ]) -> t
        | _ -> failwith "cmp_lhs: indexing requires an array pointer"
      in
      let ptr = gensym "ptr" in
      let code =
        arr_code >@ indcode
        >:: I (ptr, Gep (arr_ty, arr_op, [ Const 0L; Const 1L; indop ]))
      in
      (Ptr ty, Id ptr, code)

(* Compile a statement in context c with return typ rt. Return a new context, 
   possibly extended with new local bindings, and the instruction stream
   implementing the statement.

   Tips:
   - for local variable declarations, you will need to emit Allocas in the
     entry block of the current function using the E() constructor.

   - don't forget to add bindings to the context for local variable 
     declarations
   
   - you can avoid some work by translating For loops to the corresponding
     While loop, building the AST, and recursively calling cmp_stmt

   - you might find it helpful to reuse the code you wrote for the Call
     expression to implement the SCall statement
 *)
let rec cmp_stmt (c:Ctxt.t) (rt:Ll.ty) (stmt:Ast.stmt node) : Ctxt.t * stream =
  match stmt.elt with
  | Assn (lhs, exp) ->
      let exp_ty, exp_op, exp_code = cmp_exp c exp in
      let lhs_ty, lhs_op, lhs_code = cmp_lhs c lhs in
      (c, exp_code >@ lhs_code
      >:: I (gensym "store", Store (exp_ty, exp_op, lhs_op)))
  | Decl (id, exp) ->
      let ty, op, code = cmp_exp c exp in
      let slot = gensym id in
      let c' = Ctxt.add c id (Ptr ty, Id slot) in
      ( c', [ E (slot, Alloca ty) ]
        >@ code
        >:: I (gensym "store", Store (ty, op, Id slot)) )
  | Ret (Some exp) ->
      let ty, op, code = cmp_exp c exp in
      (c, code >:: T (Ret (ty, Some op)))
  | Ret None -> (c, [ T (Ret (Void, None)) ])
  | SCall (fname, args) ->
      let fty, fop = Ctxt.lookup fname c in
      let rty =
        match fty with
        | Ptr (Fun (_, ret)) -> ret
        | _ -> failwith "cmp_stmt: SCall requires function"
      in
      let args_code, args_ops =
        List.fold_left
          (fun (code, ops) arg ->
            let arg_ty, arg_op, arg_code = cmp_exp c arg in
            (code >@ arg_code, ops @ [ (arg_ty, arg_op) ]))
          ([], []) args
      in
      let call = gensym "call" in
      (c, args_code >:: I (call, Call (rty, fop, args_ops)))
  | If (cond, then_block, else_block) ->
      let _, cond_op, cond_code = cmp_exp c cond in
      let lbl_then = gensym "lbl_then" in
      let lbl_else = gensym "lbl_else" in
      let lbl_merge = gensym "lbl_merge" in
      let _, then_code = cmp_block c rt then_block in
      let _, else_code = cmp_block c rt else_block in
      (* Check if a branch can reach the merge *)
      let if_merge = match then_code with T _ :: _ -> true | _ -> false
      in
      let else_merge = match else_code with T _ :: _ -> true | _ -> false
      in
      let then_br = if if_merge then [] else [ T (Br lbl_merge) ] in
      let else_br = if else_merge then [] else [ T (Br lbl_merge) ] in
      let merge_lbl = if if_merge && else_merge then [] else [ L lbl_merge ]
      in
      ( c, cond_code
        >:: T (Cbr (cond_op, lbl_then, lbl_else))
        >:: L lbl_then >@ then_code >@ then_br >:: L lbl_else >@ else_code
        >@ else_br >@ merge_lbl )
  | While (cond, body) ->
      let lbl_cond = gensym "lbl_cond" in
      let lbl_body = gensym "lbl_body" in
      let lbl_exit = gensym "lbl_exit" in
      let _, cond_op, cond_code = cmp_exp c cond in
      let _, body_code = cmp_block c rt body in
      ( c,
        [ T (Br lbl_cond) ] >:: L lbl_cond >@ cond_code
        >:: T (Cbr (cond_op, lbl_body, lbl_exit))
        >:: L lbl_body >@ body_code >:: T (Br lbl_cond) >:: L lbl_exit )
  | For (inits, cond, repeat, body) ->
      (* Convert for into while*)
      let init_stmts =
        List.map (fun (id, exp) -> Ast.no_loc (Decl (id, exp))) inits
      in
      let ast_cond = match cond with Some c -> c | None -> Ast.no_loc (CBool true) in
      let full_body = match repeat with Some inc -> body @ [ inc ] | None -> body
      in
      let _, code = cmp_block c rt (init_stmts @ [ Ast.no_loc (While (ast_cond, full_body)) ]) in
      (c, code)

(* Compile a series of statements *)
and cmp_block (c:Ctxt.t) (rt:Ll.ty) (stmts:Ast.block) : Ctxt.t * stream =
  List.fold_left (fun (c, code) s -> 
      let c, stmt_code = cmp_stmt c rt s in
      c, code >@ stmt_code
    ) (c,[]) stmts

(* Adds each function identifer to the context at an appropriately translated
   type.

   NOTE: The Gid of a function is just its source name
*)
let cmp_function_ctxt (c:Ctxt.t) (p:Ast.prog) : Ctxt.t =
    List.fold_left (fun c -> function
      | Ast.Gfdecl { elt={ frtyp; fname; args } } ->
         let ft = TRef (RFun (List.map fst args, frtyp)) in
         Ctxt.add c fname (cmp_ty ft, Gid fname)
      | _ -> c
    ) c p 

(* Populate a context with bindings for global variables mapping OAT identifiers
   to LLVMlite gids and their types.

   Only a small subset of OAT expressions can be used as global initializers
   in well-formed programs. (The constructors starting with C). 
*)
let cmp_global_ctxt (c:Ctxt.t) (p:Ast.prog) : Ctxt.t =
  List.fold_left
    (fun c -> function
      | Ast.Gvdecl { elt=gd } ->
          let ty =
            match gd.init.elt with
            | CNull rty -> TRef rty
            | CBool _ -> TBool
            | CInt _ -> TInt
            | CStr _ -> TRef RString
            | CArr (elt_ty, _) -> TRef (RArray elt_ty)
            | _ -> failwith "cmp_global_ctxt: invalid global initializer"
          in
          let llty = Ptr (cmp_ty ty) in
          Ctxt.add c gd.name (llty, Gid gd.name)
      | _ -> c)
    c p

(* Compile a function declaration in global context c. Return the LLVMlite cfg
   and a list of global declarations containing the string literals appearing
   in the function.

   You will need to
   1. Allocate stack space for the function parameters using Alloca
   2. Store the function arguments in their corresponding alloca'd stack slot
   3. Extend the context with bindings for the function arguments
   4. Compile the body of the function using cmp_block
   5. Use cfg_of_stream to produce a LLVMlite cfg from the body
 *)
let cmp_fdecl (c:Ctxt.t) (f:Ast.fdecl node) : Ll.fdecl * (Ll.gid * Ll.gdecl) list =
  let { Ast.frtyp; fname; args; body } = f.elt in
  let rty = cmp_ret_ty frtyp in
  let add_params, param_code =
    List.fold_left
      (fun (ctx, stream) (p_ty, p_id) ->
        let llty = cmp_ty p_ty in
        let slot = gensym "param" in
        let alloca = E (slot, Alloca llty) in
        let store = I (gensym "store", Store (llty, Id p_id, Id slot)) in
        let ctx' = Ctxt.add ctx p_id (Ptr llty, Id slot) in
        (ctx', stream >:: store >:: alloca))
      (c, []) args
  in
  let _, code = cmp_block add_params rty body in
  let ret_void = match rty with Void -> true | _ -> false in
  let termin =
    match code with
    | L lbl :: _ -> if ret_void then [ T (Ret (Void, None)) ] else [ T (Br lbl) ]
    | T _ :: _ -> []
    | _ -> if ret_void then [ T (Ret (Void, None)) ]
        else failwith "cmp_fdecl: non-void function missing return"
  in
  let cfg, gdecls = cfg_of_stream (param_code >@ (termin @ code)) in
  let ll_fdecl =
    { Ll.f_ty = (List.map (fun (t, _) -> cmp_ty t) args, rty);
      f_param = List.map snd args; f_cfg = cfg }
  in
  (ll_fdecl, gdecls)

(* Compile a global initializer, returning the resulting LLVMlite global
   declaration, and a list of additional global declarations.

   Tips:
   - Only CNull, CBool, CInt, CStr, and CArr can appear as global initializers
     in well-formed OAT programs. Your compiler may throw an error for the other
     cases

   - OAT arrays are always handled via pointers. A global array of arrays will
     be an array of pointers to arrays emitted as additional global declarations.
*)
let rec cmp_gexp c (e:Ast.exp node) : Ll.gdecl * (Ll.gid * Ll.gdecl) list =
  match e.elt with
  | CInt i -> ((I64, GInt i), [])
  | CStr s ->
      (* Bitcast [n x i8] array to i8* pointer *)
      let sgid = gensym "sgid" in
      let arr_ty = Array (String.length s + 1, I8) in (* null terminator *)
      let str = (arr_ty, GString s) in
      let pty = Ptr I8 in
      ((pty, GBitcast (Ptr arr_ty, GGid sgid, pty)), [ (sgid, str) ])
  | CNull rty ->
      let ty = cmp_ty (TRef rty) in
      ((ty, GNull), [])
  | CBool b -> ((I1, GInt (if b then 1L else 0L)), [])
  | CArr (elt_ty, elems) ->
      (* Pointer to {i64, [n x T]} *)
      let ty = cmp_ty elt_ty in
      let len = List.length elems in
      let elems, addls =
        List.fold_right
          (fun exp (vals, acc) ->
            let (ty_i, init_i), addl = cmp_gexp c exp in
            ((ty_i, init_i) :: vals, addl @ acc))
          elems ([], [])
      in
      let agid = gensym "agid" in
      let struct_ty = Struct [ I64; Array (len, ty) ] in
      let struct_code =
        GStruct [ (I64, GInt (Int64.of_int len));
                  (Array (len, ty), GArray elems); ]
      in
      let pty = cmp_ty (TRef (RArray elt_ty)) in
      let arr = (struct_ty, struct_code) in
      let init = GBitcast (Ptr struct_ty, GGid agid, pty) in
      ((pty, init), addls @ [ (agid, arr) ])
  | _ -> failwith "cmp_gexp: invalid global initializer"

(* Oat internals function context ------------------------------------------- *)
let internals = [
    "oat_alloc_array",         Ll.Fun ([I64], Ptr I64)
  ]

(* Oat builtin function context --------------------------------------------- *)
let builtins =
  [ "array_of_string",  cmp_rty @@ RFun ([TRef RString], RetVal (TRef(RArray TInt)))
  ; "string_of_array",  cmp_rty @@ RFun ([TRef(RArray TInt)], RetVal (TRef RString))
  ; "length_of_string", cmp_rty @@ RFun ([TRef RString],  RetVal TInt)
  ; "string_of_int",    cmp_rty @@ RFun ([TInt],  RetVal (TRef RString))
  ; "string_cat",       cmp_rty @@ RFun ([TRef RString; TRef RString], RetVal (TRef RString))
  ; "print_string",     cmp_rty @@ RFun ([TRef RString],  RetVoid)
  ; "print_int",        cmp_rty @@ RFun ([TInt],  RetVoid)
  ; "print_bool",       cmp_rty @@ RFun ([TBool], RetVoid)
  ]

(* Compile a OAT program to LLVMlite *)
let cmp_prog (p:Ast.prog) : Ll.prog =
  (* add built-in functions to context *)
  let init_ctxt = 
    List.fold_left (fun c (i, t) -> Ctxt.add c i (Ll.Ptr t, Gid i))
      Ctxt.empty builtins
  in
  let fc = cmp_function_ctxt init_ctxt p in

  (* build global variable context *)
  let c = cmp_global_ctxt fc p in

  (* compile functions and global variables *)
  let fdecls, gdecls = 
    List.fold_right (fun d (fs, gs) ->
        match d with
        | Ast.Gvdecl { elt=gd } -> 
           let ll_gd, gs' = cmp_gexp c gd.init in
           (fs, (gd.name, ll_gd)::gs' @ gs)
        | Ast.Gfdecl fd ->
           let fdecl, gs' = cmp_fdecl c fd in
           (fd.elt.fname,fdecl)::fs, gs' @ gs
      ) p ([], [])
  in

  (* gather external declarations *)
  let edecls = internals @ builtins in
  { tdecls = []; gdecls; fdecls; edecls }
