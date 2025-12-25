open Ast
open Astlib
open Tctxt

(* Error Reporting ---------------------------------------------------------- *)
(* NOTE: Use type_error to report error messages for ill-typed programs. *)

exception TypeError of string

let type_error (l : 'a node) (err : string) = 
  let (_, (s, e), _) = l.loc in
  raise (TypeError (Printf.sprintf "[%d, %d] %s" s e err))


(* initial context: G0 ------------------------------------------------------ *)
(* The Oat types of the Oat built-in functions *)
let builtins =
  [ "array_of_string",  ([TRef RString],  RetVal (TRef(RArray TInt)))
  ; "string_of_array",  ([TRef(RArray TInt)], RetVal (TRef RString))
  ; "length_of_string", ([TRef RString],  RetVal TInt)
  ; "string_of_int",    ([TInt], RetVal (TRef RString))
  ; "string_cat",       ([TRef RString; TRef RString], RetVal (TRef RString))
  ; "print_string",     ([TRef RString],  RetVoid)
  ; "print_int",        ([TInt], RetVoid)
  ; "print_bool",       ([TBool], RetVoid)
  ]

(* binary operation types --------------------------------------------------- *)
let typ_of_binop : Ast.binop -> Ast.ty * Ast.ty * Ast.ty = function
  | Add | Mul | Sub | Shl | Shr | Sar | IAnd | IOr -> (TInt, TInt, TInt)
  | Lt | Lte | Gt | Gte -> (TInt, TInt, TBool)
  | And | Or -> (TBool, TBool, TBool)
  | Eq | Neq -> failwith "typ_of_binop called on polymorphic == or !="

(* unary operation types ---------------------------------------------------- *)
let typ_of_unop : Ast.unop -> Ast.ty * Ast.ty = function
  | Neg | Bitnot -> (TInt, TInt)
  | Lognot       -> (TBool, TBool)

(* subtyping ---------------------------------------------------------------- *)
(* Decides whether H |- t1 <: t2 
    - assumes that H contains the declarations of all the possible struct types

    - you will want to introduce addition (possibly mutually recursive) 
      helper functions to implement the different judgments of the subtyping
      relation. We have included a template for subtype_ref to get you started.
      (Don't forget about OCaml's 'and' keyword.)
*)
let rec subtype (c : Tctxt.t) (t1 : Ast.ty) (t2 : Ast.ty) : bool =
  match t1, t2 with
  (* SUB_SUB_INT - int is a subtype of int *)
  | TInt, TInt -> true
  
  (* SUB_SUB_BOOL - bool is a subtype of bool *)
  | TBool, TBool -> true

  (* SUB_SUB_REF - non-nullable refs subtype when inner refs subtype *)
  | TRef r1, TRef r2 -> subtype_r c r1 r2
  
  (* SUB_SUB_NREF - nullable refs subtype when inner refs subtype *)
  | TNullRef r1, TNullRef r2 -> subtype_r c r1 r2
  
  (* SUB_SUB_NRREF - non-nullable ref is subtype of nullable ref *)
  (* This allows using a definitely-non-null value where null is permitted *)
  | TRef r1, TNullRef r2 -> subtype_r c r1 r2

  (* All other combinations are not subtypes *)
  | _ -> false

(* Reference type subtyping: H |-r r1 <: r2 *)
and subtype_r (c : Tctxt.t) (r1 : Ast.rty) (r2 : Ast.rty) : bool =
  (* Quick check: if reference types are structurally equal, they subtype *)
  if r1 = r2 then
    true
  else
    match r1, r2 with
    (* SUB_SUBR_STRING - string is a subtype of string *)
    | RString, RString -> true

    (* SUB_SUBR_ARRAY - arrays are INVARIANT *)
    (* Array types subtype only if element types are EXACTLY equal *)
    (* This prevents unsound operations like storing int into bool[] *)
    | RArray t1, RArray t2 -> t1 = t2

    (* SUB_SUBR_STRUCT - ordered-prefix width subtyping *)
    (* Struct S1 <: S2 if S2's fields are a prefix of S1's fields *)
    (* This allows using a struct with more fields where fewer are expected *)
    | RStruct s1, RStruct s2 -> struct_prefix_subtype c s1 s2

    (* SUB_SUBR_FUNT - function subtyping *)
    (* Functions are contravariant in arguments, covariant in return type *)
    (* (T2 -> R1) <: (T1 -> R2) when T1 <: T2 and R1 <: R2 *)
    | RFun (args1, ret1), RFun (args2, ret2) ->
        (* Must have same arity *)
        List.length args1 = List.length args2
        (* Each arg in supertype must be subtype of corresponding arg in subtype *)
        && List.for_all2 (fun a1 a2 -> subtype c a2 a1) args1 args2
        (* Return type is covariant *)
        && subtype_ret c ret1 ret2

    (* All other reference type combinations are not subtypes *)
    | _ -> false

(* SUB_SUBR_STRUCT - Ordered-prefix width struct subtyping *)
and struct_prefix_subtype (c : Tctxt.t) (s1 : id) (s2 : id) : bool =
  match lookup_struct_option s1 c, lookup_struct_option s2 c with
  | Some fs1, Some fs2 ->
      (* Check that fs2 is a prefix of fs1 with exact field matching *)
      let rec check_prefix fields1 fields2 =
        match fields1, fields2 with
        (* Base case: all fields of S2 have been matched successfully *)
        | _, [] -> true
        
        (* Recursive case: check current field and continue *)
        | f1 :: rest1, f2 :: rest2 ->
            (* Field names must match exactly *)
            f1.fieldName = f2.fieldName
            (* Field types must match exactly (no subtyping on fields) *)
            && f1.ftyp = f2.ftyp
            (* Continue checking remaining fields *)
            && check_prefix rest1 rest2
        
        (* Error case: S2 has more fields than S1 - not a valid prefix *)
        | [], _ -> false
      in
      check_prefix fs1 fs2
  
  (* If either struct is not defined, subtyping fails *)
  | _ -> false

(* Return type subtyping: lifts value subtyping to return types *)
and subtype_ret (c : Tctxt.t) (rt1 : Ast.ret_ty) (rt2 : Ast.ret_ty) : bool =
  match rt1, rt2 with
  (* SUB_SUBRET_SVOID - void return is subtype of void return *)
  | RetVoid, RetVoid -> true
  
  (* SUB_SUBRET_RTTYP - value returns subtype when values subtype *)
  | RetVal t1, RetVal t2 -> subtype c t1 t2
  
  (* Void and value returns are not compatible *)
  | _ -> false

(* Decides whether H |-r ref1 <: ref2 *)
and subtype_ref (c : Tctxt.t) (t1 : Ast.rty) (t2 : Ast.rty) : bool =
  subtype c (TRef t1) (TRef t2)


(* well-formed types -------------------------------------------------------- *)
(* Implement a (set of) functions that check that types are well formed according
   to the H |- t and related inference rules

    - the function should succeed by returning () if the type is well-formed
      according to the rules

    - the function should fail using the "type_error" helper function if the 
      type is not well formed

    - l is just an ast node that provides source location information for
      generating error messages (it's only needed for the type_error generation)

    - tc contains the structure definition context
 *)
let rec typecheck_ty (l : 'a Ast.node) (tc : Tctxt.t) (t : Ast.ty) : unit =
  match t with
  (* WF_TYPOKOKINT - int is always well-formed *)
  | TInt -> ()
  
  (* WF_TYPOKOKBOOL - bool is always well-formed *)
  | TBool -> ()
  
  (* WF_TYPOKOKREFT - ref is well-formed if inner ref type is *)
  | TRef r -> typecheck_ty_ref l tc r
  
  (* WF_TYPOKOKREFTQ - ref? is well-formed if inner ref type is *)
  | TNullRef r -> typecheck_ty_ref l tc r

(* Check reference type well-formedness: H |-r ref *)
and typecheck_ty_ref (l : 'a Ast.node) (tc : Tctxt.t) (r : Ast.rty) : unit =
  match r with
  (* WF_REFTOKOKSTRING - string is always well-formed *)
  | RString -> ()
  
  (* WF_REFTOKOKSTRUCT - struct is well-formed if defined in H *)
  | RStruct struct_id ->
      begin match lookup_struct_option struct_id tc with
      | Some _ -> ()  (* Struct is defined, type is well-formed *)
      | None -> type_error l ("unknown struct " ^ struct_id)
      end
  
  (* WF_REFTOKOKARRAY - array is well-formed if element type is *)
  | RArray elem_ty -> typecheck_ty l tc elem_ty
  
  (* WF_REFTOKOKFUNT - function is well-formed if all arg/ret types are *)
  | RFun (param_types, return_type) ->
      (* Check each parameter type is well-formed *)
      List.iter (typecheck_ty l tc) param_types;
      (* Check return type is well-formed *)
      typecheck_ty_ret l tc return_type

(* Check return type well-formedness: H |-rt rt *)
and typecheck_ty_ret (l : 'a Ast.node) (tc : Tctxt.t) (t : Ast.ret_ty) : unit =
  match t with
  (* WF_RTYPOKVOIDOK - void return is always well-formed *)
  | RetVoid -> ()
  
  (* WF_RTYPOKRTYPOK - value return is well-formed if type is *)
  | RetVal ty -> typecheck_ty l tc ty

(* Ensure that 'h' is a subtype of 'e' *)
let ensure_subtype (where : 'a node) (tc : Tctxt.t) (h : Ast.ty) (e : Ast.ty) m =
  if subtype tc h e then () 
  else type_error where m

(* Ensure two types are mutually subtypes (required for == and != operators) *)
let ensure_compatible where tc t1 t2 m =
  if subtype tc t1 t2 && subtype tc t2 t1 then () 
  else type_error where m

(* Ensure a type is bool (used for conditions in if/while/for) *)
let ensure_bool where tc ty m = 
  ensure_subtype where tc ty TBool m

(* Ensure a list has no duplicate elements (used for parameter/field names) *)
let ensure_distinct where xs m =
  let rec has_duplicates = function 
    | [] -> false 
    | x :: rest -> List.exists ((=) x) rest || has_duplicates rest 
  in
  if has_duplicates xs then type_error where m

(* typechecking expressions ------------------------------------------------- *)
(* Typechecks an expression in the typing context c, returns the type of the
   expression.  This function should implement the inference rules given in the
   oat.pdf specification.  There, they are written:

       H; G; L |- exp : t

   See tctxt.ml for the implementation of the context c, which represents the
   four typing contexts: H - for structure definitions G - for global
   identifiers L - for local identifiers

   Returns the (most precise) type for the expression, if it is type correct
   according to the inference rules.

   Uses the type_error function to indicate a (useful!) error message if the
   expression is not type correct.  The exact wording of the error message is
   not important, but the fact that the error is raised, is important.  (Our
   tests also do not check the location information associated with the error.)

   Notes: - Structure values permit the programmer to write the fields in any
   order (compared with the structure definition).  This means that, given the
   declaration struct T { a:int; b:int; c:int } The expression new T {b=3; c=4;
   a=1} is well typed.  (You should sort the fields to compare them.)

*)
let rec typecheck_exp (c : Tctxt.t) (e : Ast.exp node) : Ast.ty =
  match e.elt with
  
  (* TYP_INT - Integer literal has type int *)
  | CInt _ -> TInt
  
  (* TYP_BOOL_TRUE / TYP_BOOL_FALSE - Boolean literal has type bool *)
  | CBool _ -> TBool
  
  (* TYP_STRING - String literal has type ref string *)
  | CStr _ -> TRef RString
  
  (* TYP_NULL - null literal has type ref? r *)
  (* The reference type r must be well-formed in the struct context H *)
  | CNull r -> 
      typecheck_ty e c (TNullRef r); 
      TNullRef r
  
  (* TYP_LHS - Left-hand side expression (variable/index/proj) *)
  | Lhs l -> fst (typecheck_lhs c l)
  
  (* TYP_UOP - Unary operators (-, !, ~) *)
  (* Operand type must match expected type for the operator *)
  (* Returns the result type specified by the operator *)
  | Uop (op, operand) ->
      let (arg_ty, res_ty) = typ_of_unop op in
      let act_ty = typecheck_exp c operand in
      ensure_subtype operand c act_ty arg_ty "unexpected operand type";
      res_ty
  
  (* TYP_BOP - Binary operators *)
  (* Special handling for polymorphic equality (== and !=) *)
  | Bop (op, lhs, rhs) ->
      begin match op with
      (* TYP_EQ / TYP_NEQ - Polymorphic equality *)
      (* Both operands must be mutually subtypes (t1 <: t2 AND t2 <: t1) *)
      | Eq | Neq ->
          let lhs_ty = typecheck_exp c lhs in
          let rhs_ty = typecheck_exp c rhs in
          ensure_compatible e c lhs_ty rhs_ty "incompatible operands for equality";
          TBool
      
      (* Each operator has fixed operand types and result type *)
      | _ ->
          let (lhs_ty, rhs_ty, res_ty) = typ_of_binop op in
          let act_lhs = typecheck_exp c lhs in
          let act_rhs = typecheck_exp c rhs in
          ensure_subtype lhs c act_lhs lhs_ty "binary operator type mismatch";
          ensure_subtype rhs c act_rhs rhs_ty "binary operator type mismatch";
          res_ty
      end
  
  (* TYP_CARR - Array literal [e1, ..., en] *)
  (* All elements must have types that are subtypes of the declared type *)
  (* Returns ref T[] where T is the element type *)
  | CArr (elem_ty, initializers) ->
      typecheck_ty e c elem_ty;
      List.iter (fun init_exp ->
        let init_ty = typecheck_exp c init_exp in
        ensure_subtype init_exp c init_ty elem_ty "array element mismatch"
      ) initializers;
      TRef (RArray elem_ty)
  
  (* TYP_NEWARRAY - Default-initialized array new T[size] *)
  (* Only int, bool, and ref? have defaults *)
  (* Non-nullable references (ref) CANNOT be default-initialized *)
  | NewArr (elem_ty, size_exp) ->
      typecheck_ty e c elem_ty;
      let size_ty = typecheck_exp c size_exp in
      ensure_subtype size_exp c size_ty TInt "array size must be int";
      begin match elem_ty with
      | TInt | TBool | TNullRef _ -> TRef (RArray elem_ty)
      | TRef _ -> type_error e "array elements has no default value";
      end
  
  (* TYP_NEWARRAYINIT - Explicitly-initialized array *)
  | NewArrInit (elem_ty, size_exp, index_var, init_body) ->
      typecheck_ty e c elem_ty;
      let size_ty = typecheck_exp c size_exp in
      ensure_subtype size_exp c size_ty TInt "array size must be int";

      if Option.is_some (lookup_local_option index_var c) then
        type_error e ("variable " ^ index_var ^ " already exists");
      
      (* Create extended context with index variable bound to int *)
      let context = add_local c index_var TInt in
      let body_ty = typecheck_exp context init_body in
      ensure_subtype init_body context body_ty elem_ty "initializer has wrong type";
      TRef (RArray elem_ty)
  
  (* TYP_LENGTH - Array length operator length(e) *)
  (* Array must be non-nullable (ref T[], not ref? T[]) *)
  (* Returns int (the length of the array) *)
  | Length array_exp ->
      let array_ty = typecheck_exp c array_exp in
      begin match array_ty with
      | TRef (RArray _) -> TInt
      | TNullRef (RArray _) -> type_error array_exp "cannot apply length to nullable array"
      | _ -> type_error array_exp "cannot apply length to non-array"
      end
  
  (* TYP_STRUCTEX - Struct literal new S {f1=e1, ..., fn=en} *)
  (* Fields may appear in ANY ORDER in the literal *)
  (* ALL declared fields must be present, NO extra fields allowed *)
  (* Each field value must have type compatible with declared field type *)
  | CStruct (struct_name, field_inits) ->
      (* Look up the struct definition in H context *)
      begin match lookup_struct_option struct_name c with
      | None -> type_error e ("unknown struct " ^ struct_name)
      | Some declared_fields ->
          (* Sort both declared and provided fields by name for comparison *)
          let sorted_decl = List.sort (fun f1 f2 -> compare f1.fieldName f2.fieldName) declared_fields in
          let sorted_init = List.sort (fun (n1, _) (n2, _) -> compare n1 n2) field_inits in
          
          (* Field count must match exactly *)
          if List.length sorted_decl <> List.length sorted_init then
            type_error e "struct literal has wrong field count";
          
          (* Validate each field name and type in sorted order *)
          List.iter2 (fun decl_field (init_name, init_exp) ->
            if decl_field.fieldName <> init_name then 
              type_error init_exp "struct field name mismatch";
            let init_ty = typecheck_exp c init_exp in
            if not (subtype c init_ty decl_field.ftyp) then 
              type_error init_exp "struct field incompatible"
          ) sorted_decl sorted_init;
          TRef (RStruct struct_name)
      end
  
  (* TYP_CALL - Function call e(e1, ..., en) *)
  (* Callee must have function type (ref or ref? of function) *)
  (* Cannot call nullable function references (ref? fun) *)
  (* Argument count must match parameter count *)
  (* Each argument type must be subtype of corresponding parameter type *)
  (* Cannot use void-returning functions as expressions *)
  | Call (callee, arguments) ->
      (* Typecheck the callee expression *)
      let callee_ty = typecheck_exp c callee in
      begin match callee_ty with
      (* Non-nullable function reference: safe to call *)
      | TRef (RFun (param_types, return_type)) ->
          if List.length param_types <> List.length arguments then
            type_error e "wrong number of arguments";
          
          List.iter2 (fun expected_ty arg ->
            let act_ty = typecheck_exp c arg in
            ensure_subtype arg c act_ty expected_ty "argument type mismatch"
          ) param_types arguments;
          
          (* Extract and return the result type *)
          begin match return_type with
          | RetVoid -> type_error e "void function used as expression"
          | RetVal res_ty -> res_ty
          end
      
      (* Cannot call nullable function references *)
      | TNullRef (RFun _) -> type_error callee "call on nullable function reference"
      
      (* Not a function type at all *)
      | _ -> type_error callee "expression is not callable"
      end

(* Typechecks a lhs expression in the typing context c.  Returns the
   type of result, along with a boolean flag indicating whether
   the lhs is "assignable".
   INVARIANT:
     If the flag is true, we can think of lhs as denoting a reference
     to a value of the returned type.

     If the flag is false, the lhs is a (globally defined) function
     pointer (which cannot be written to).
 *)
and typecheck_lhs (c : Tctxt.t) (l : Ast.lhs node) : Ast.ty * bool =
  match l.elt with
  
  (* Variable identifier - could be local, global, or function *)
  (* Lookup order: Local scope first, then global scope *)
  | Id identifier ->
      (* First, check if identifier is bound in local scope *)
      begin match lookup_local_option identifier c with
      (* TYP_LOCAL - Local variable *)
      (* Local variables are always assignable *)
      | Some local_ty -> (local_ty, true)
      
      (* Not in local scope, check global scope *)
      | None ->
          begin match lookup_global_option identifier c with
          (* Identifier not bound in any scope - error *)
          | None -> type_error l ("unbound identifier " ^ identifier)
          
          (* TYP_FUNCTION_ID - Function identifier *)
          (* Functions are NOT assignable (cannot reassign function pointers) *)
          | Some (TRef (RFun _) as fn_ty)
          | Some (TNullRef (RFun _) as fn_ty) -> (fn_ty, false)
          
          (* TYP_GLOBAL - Global variable *)
          (* Global variables are assignable *)
          | Some global_ty -> (global_ty, true)
          end
      end
  
  (* Array indexing: arr[idx] *)
  (* Array must be non-nullable (ref T[], not ref? T[]) *)
  (* Index must be int type *)
  (* Returns (element_type, true) - array elements are assignable *)
  | Index (array_exp, index_exp) ->
      let array_ty = typecheck_exp c array_exp in
      let index_ty = typecheck_exp c index_exp in
      
      (* Index must be integer type *)
      ensure_subtype index_exp c index_ty TInt "array index must be int";
      
      (* Array must be non-nullable reference *)
      (* This prevents null pointer dereference at runtime *)
      begin match array_ty with
      | TRef (RArray element_ty) -> (element_ty, true)
      | TNullRef (RArray _) -> type_error array_exp "indexing nullable array"
      | _ -> type_error array_exp "indexing non-array"
      end
  
  (* Struct field projection: struct.field *)
  (* Struct must be non-nullable (ref S, not ref? S) *)
  (* Field must be declared in the struct definition *)
  (* Returns (field_type, true) - struct fields are assignable *)
  | Proj (struct_exp, field_name) ->
      let struct_ty = typecheck_exp c struct_exp in
      
      (* Must be non-nullable reference *)
      (* This prevents null pointer dereference at runtime *)
      begin match struct_ty with
      | TRef (RStruct struct_id) ->
          begin match lookup_field_option struct_id field_name c with
          | Some field_ty -> (field_ty, true)
          | None -> type_error struct_exp ("struct has no field " ^ field_name)
          end
      | TNullRef (RStruct _) -> type_error struct_exp "projecting nullable struct"
      | _ -> type_error struct_exp "projection on non-struct"
      end

(* statements --------------------------------------------------------------- *)

(* Helper: typecheck a block and track return behavior *)
let rec typecheck_block (tc : Tctxt.t) (stmts : Ast.block) (to_ret : ret_ty) : Tctxt.t * bool =
  List.fold_left (fun (ctx, did_return) stmt ->
    if did_return then type_error stmt "unreachable statement after return"
    else typecheck_stmt ctx stmt to_ret
  ) (tc, false) stmts

(* Typecheck a statement 
   This function should implement the statment typechecking rules from oat.pdf.  

   Inputs:
    - tc: the type context
    - s: the statement node
    - to_ret: the desired return type (from the function declaration)

   Returns:
     - the new type context (which includes newly declared variables in scope
       after this statement)

     - A boolean indicating the return behavior of a statement:
        false:  might not return
        true: definitely returns 

        in the branching statements, the return behavior of the branching 
        statement is the conjunction of the return behavior of the two 
        branches: both both branches must definitely return in order for 
        the whole statement to definitely return.

        Intuitively: if one of the two branches of a conditional does not 
        contain a return statement, then the entire conditional statement might 
        not return.
  
        looping constructs never definitely return 

   Uses the type_error function to indicate a (useful!) error message if the
   statement is not type correct.  The exact wording of the error message is
   not important, but the fact that the error is raised, is important.  (Our
   tests also do not check the location information associated with the error.)

   - You will probably find it convenient to add a helper function that implements the 
     block typecheck rules.
*)
and typecheck_stmt (tc : Tctxt.t) (s:Ast.stmt node) (to_ret:ret_ty) : Tctxt.t * bool =
  match s.elt with
  
  (* TYP_ASSN - Assignment statement *)
  | Assn (lhs, rhs) ->
      let (lhs_ty, assignable) = typecheck_lhs tc lhs in
      if not assignable then type_error lhs "cannot assign to function name";
      let rhs_ty = typecheck_exp tc rhs in
      ensure_subtype rhs tc rhs_ty lhs_ty "assignment type mismatch";
      (tc, false)
  
  (* TYP_DECL - Local variable declaration *)
  | Decl (vname, init_exp) ->
      if Option.is_some (lookup_local_option vname tc) then
        type_error s ("variable " ^ vname ^ " already exists");
      let init_ty = typecheck_exp tc init_exp in
      (add_local tc vname init_ty, false)
  
  (* TYP_RETVOID - Return without value *)
  | Ret None ->
      begin match to_ret with
      | RetVoid -> (tc, true)
      | RetVal _ -> type_error s "return value required"
      end
  
  (* TYP_RETT - Return with value *)
  | Ret (Some ret_exp) ->
      begin match to_ret with
      | RetVoid -> type_error ret_exp "void function cannot return value"
      | RetVal expected_ty ->
          let act_ty = typecheck_exp tc ret_exp in
          ensure_subtype ret_exp tc act_ty expected_ty "return type mismatch";
          (tc, true)
      end
  
  (* TYP_SCALL - Statement call (void-returning function) *)
  | SCall (callee, arguments) ->
      (* Typecheck callee expression *)
      let callee_ty = typecheck_exp tc callee in
      begin match callee_ty with
      (* Non-nullable function with void return *)
      | TRef (RFun (param_types, RetVoid)) ->
          if List.length param_types <> List.length arguments then
            type_error s "wrong number of arguments";
          List.iter2 (fun expected_ty arg ->
            let act_ty = typecheck_exp tc arg in
            ensure_subtype arg tc act_ty expected_ty "argument type mismatch"
          ) param_types arguments;
          (tc, false)
      (* Non-void function: cannot drop return value *)
      | TRef (RFun (_, RetVal _)) -> type_error callee "cannot drop non-void return value"
      | TNullRef (RFun _) -> type_error callee "call on nullable function"
      | _ -> type_error callee "call expects a function"
      end
  
  (* TYP_IF - Conditional statement *)
  | If (condition, then_branch, else_branch) ->
      let cond_ty = typecheck_exp tc condition in
      ensure_bool condition tc cond_ty "condition must be bool";
      let (_, then_returns) = typecheck_block tc then_branch to_ret in
      let (_, else_returns) = typecheck_block tc else_branch to_ret in
      (tc, then_returns && else_returns)
  
  (* TYP_IFQ - Checked null downcast (if? statement) *)
  | Cast (target_rty, bound_var, test_exp, notnull_branch, null_branch) ->
      if Option.is_some (lookup_local_option bound_var tc) then
        type_error s ("variable " ^ bound_var ^ " already declared");
      typecheck_ty s tc (TRef target_rty);
      let test_ty = typecheck_exp tc test_exp in
      begin match test_ty with
      | TNullRef source_rty ->
          (* Source reference type must be subtype of target: H |- ref' ≤ ref *)
          if not (subtype_r tc source_rty target_rty) then
            type_error test_exp "cast target incompatible with expression type";
          (* In notnull branch, bound variable has non-nullable type *)
          let notnull_ctx = add_local tc bound_var (TRef target_rty) in
          let (_, notnull_returns) = typecheck_block notnull_ctx notnull_branch to_ret in
          (* In null branch, variable is not bound *)
          let (_, null_returns) = typecheck_block tc null_branch to_ret in
          (tc, notnull_returns && null_returns)
      | _ -> type_error test_exp "if? requires nullable reference"
      end
  
  (* TYP_WHILE - While loop *)
  (* Loops NEVER definitely return because they may not execute *)
  | While (condition, loop_body) ->
      let cond_ty = typecheck_exp tc condition in
      ensure_bool condition tc cond_ty "while condition must be bool";
      ignore (typecheck_block tc loop_body to_ret);
      (tc, false)
  
  (* TYP_FOR - For loop *)
  (* Loops NEVER definitely return because they may not execute *)
  | For (init_decls, guard_opt, update_opt, loop_body) ->
      let loop_ctx = List.fold_left (fun ctx (vname, init_exp) ->
        if Option.is_some (lookup_local_option vname ctx) then
          type_error s ("variable " ^ vname ^ " already declared");
        let init_ty = typecheck_exp ctx init_exp in
        add_local ctx vname init_ty
      ) tc init_decls in
      
      (* Validate optional condition (true if absent) *)
      begin match guard_opt with
      | None -> ()
      | Some guard_exp ->
          let guard_ty = typecheck_exp loop_ctx guard_exp in
          ensure_bool guard_exp loop_ctx guard_ty "for guard must be bool"
      end;
      
      (* Validate optional update statement *)
      begin match update_opt with
      | None -> ()
      | Some update_stmt ->
          let (_, update_returns) = typecheck_stmt loop_ctx update_stmt to_ret in
          (* pnameUpdate statement must not definitely return *)
          if update_returns then
            type_error update_stmt "for update statement cannot definitely return"
      end;
      
      ignore (typecheck_block loop_ctx loop_body to_ret);
      (tc, false)


(* struct type declarations ------------------------------------------------- *)

(* Helper function to look for duplicate field names *)
let rec check_dups (fs : field list) =
  match fs with
  | [] -> false
  | h :: t -> (List.exists (fun x -> x.fieldName = h.fieldName) t) || check_dups t

let typecheck_tdecl (tc : Tctxt.t) (id : id) (fs : field list)  (l : 'a Ast.node) : unit =
  if check_dups fs
  then type_error l ("repeated fields in " ^ id) 
  else List.iter (fun f -> typecheck_ty l tc f.ftyp) fs

(* function declarations ---------------------------------------------------- *)
(* typecheck a function declaration 
    - ensures formal parameters are distinct
    - extends the local context with the types of the formal parameters to the 
      function
    - typechecks the body of the function (passing in the expected return type
    - checks that the function actually returns
*)
let typecheck_fdecl (tc : Tctxt.t) (f : Ast.fdecl) (l : 'a Ast.node) : unit =
  (* Extract parameter names for duplicate checking *)
  let pnames = List.map snd f.args in
  ensure_distinct l pnames "duplicate parameter names";
  
  List.iter (fun (param_ty, _) -> typecheck_ty l tc param_ty) f.args;
  
  (* Build local context with parameters (clear existing locals) *)
  let function_ctx =
    List.fold_left
      (fun ctx (param_ty, pname) -> add_local ctx pname param_ty)
      { tc with locals = [] }
      f.args
  in
  
  let (_, body_returns) = typecheck_block function_ctx f.body f.frtyp in
  (* Non-void functions must definitely return *)
  (* Void functions are allowed to not return *)
  if not body_returns then
    begin match f.frtyp with
    | RetVoid -> ()
    | RetVal _ -> type_error l ("function " ^ f.fname ^ " may not return")
    end

(* creating the typchecking context ----------------------------------------- *)

(* The following functions correspond to the
   judgments that create the global typechecking context.

   create_struct_ctxt: - adds all the struct types to the struct 'H'
   context (checking to see that there are no duplicate fields

     H |-s prog ==> H'


   create_function_ctxt: - adds the the function identifiers and their
   types to the 'G' context (ensuring that there are no redeclared
   function identifiers)

     H ; G1 |-f prog ==> G2


   create_global_ctxt: - typechecks the global initializers and adds
   their identifiers to the 'G' global context

     H ; G1 |-g prog ==> G2    


   NOTE: global initializers may mention function identifiers as
   constants, but can mention only other global values that were declared earlier
*)

(* TYP_STDECL - Build struct context H *)
let rec create_struct_ctxt (p : Ast.prog) : Tctxt.t =
  List.fold_left (fun ctx declaration ->
    match declaration with
    | Gtdecl ({elt=(struct_name, struct_fields)} as node) ->
        if Option.is_some (lookup_struct_option struct_name ctx) then
          type_error node ("struct " ^ struct_name ^ " redefined");
        add_struct ctx struct_name struct_fields
    | _ -> ctx
  ) Tctxt.empty p

(* TYP_FFDECL - Build function context G *)
let rec create_function_ctxt (tc : Tctxt.t) (p : Ast.prog) : Tctxt.t =
  (* Add built-in functions to context *)
  let ctx_with_builtins =
    List.fold_left
      (fun ctx (builtin_name, (builtin_params, builtin_ret)) ->
        add_global ctx builtin_name (TRef (RFun (builtin_params, builtin_ret)))
      )
      tc
      builtins
  in
  (* Add user-defined functions *)
  List.fold_left (fun ctx declaration ->
    match declaration with
    | Gfdecl ({elt=func_decl} as node) ->
        if Option.is_some (lookup_global_option func_decl.fname ctx) then
          type_error node ("function " ^ func_decl.fname ^ " redefined");
        let param_types = List.map fst func_decl.args in
        let func_type = TRef (RFun (param_types, func_decl.frtyp)) in
        add_global ctx func_decl.fname func_type
    | _ -> ctx
  ) ctx_with_builtins p

(* TYP_GGDECL - Build global variable context G *)
let rec create_global_ctxt (tc : Tctxt.t) (p : Ast.prog) : Tctxt.t =
  List.fold_left (fun ctx declaration ->
    match declaration with
    | Gvdecl ({elt=global_var} as node) ->
        if Option.is_some (lookup_global_option global_var.name ctx) then
          type_error node ("global " ^ global_var.name ^ " redefined");
        let ctx_no_locals = { ctx with locals = [] } in
        let init_ty = typecheck_exp ctx_no_locals global_var.init in
        add_global ctx global_var.name init_ty
    | _ -> ctx
  ) tc p


(* This function implements the |- prog and the H ; G |- prog 
   rules of the oat.pdf specification.   
*)
let typecheck_program (p:Ast.prog) : unit =
  let sc = create_struct_ctxt p in
  let fc = create_function_ctxt sc p in
  let tc = create_global_ctxt fc p in
  List.iter (fun p ->
    match p with
    | Gfdecl ({elt=f} as l) -> typecheck_fdecl tc f l
    | Gtdecl ({elt=(id, fs)} as l) -> typecheck_tdecl tc id fs l 
    | _ -> ()) p
