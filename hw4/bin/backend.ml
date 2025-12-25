(* ll ir compilation -------------------------------------------------------- *)

open Ll
open X86

module Platform = Util.Platform

(* Overview ----------------------------------------------------------------- *)

(* We suggest that you spend some time understanding this entire file and
   how it fits with the compiler pipeline before making changes.  The suggested
   plan for implementing the compiler is provided on the project web page.
*)


(* helpers ------------------------------------------------------------------ *)

(* Map LL comparison operations to X86 condition codes *)
let compile_cnd = function
  | Ll.Eq  -> X86.Eq
  | Ll.Ne  -> X86.Neq
  | Ll.Slt -> X86.Lt
  | Ll.Sle -> X86.Le
  | Ll.Sgt -> X86.Gt
  | Ll.Sge -> X86.Ge

let imm_of_int (n:int) = Imm (Lit (Int64.of_int n))

(* STUBWITH *)

(* locals and layout -------------------------------------------------------- *)

(* One key problem in compiling the LLVM IR is how to map its local
   identifiers to X86 abstractions.  For the best performance, one
   would want to use an X86 register for each LLVM %uid.  However,
   since there are an unlimited number of %uids and only 16 registers,
   doing so effectively is quite difficult.  We will see later in the
   course how _register allocation_ algorithms can do a good job at
   this.

   A simpler, but less performant, implementation is to map each %uid
   in the LLVM source to a _stack slot_ (i.e. a region of memory in
   the stack).  Since LLVMlite, unlike real LLVM, permits %uid locals
   to store only 64-bit data, each stack slot is an 8-byte value.

   [ NOTE: For compiling LLVMlite, even i1 data values should be
   represented as a 8-byte quad. This greatly simplifies code
   generation. ]

   We call the datastructure that maps each %uid to its stack slot a
   'stack layout'.  A stack layout maps a uid to an X86 operand for
   accessing its contents.  For this compilation strategy, the operand
   is always an offset from %rbp (in bytes) that represents a storage slot in
   the stack.
*)

type layout = (uid * X86.operand) list

(* A context contains the global type declarations (needed for getelementptr
   calculations) and a stack layout. *)
type ctxt = { tdecls : (tid * ty) list
            ; layout : layout
            }

(* useful for looking up items in tdecls or layouts *)
let lookup m x = List.assoc x m


(* compiling operands  ------------------------------------------------------ *)

(* LLVM IR instructions support several kinds of operands.

   LL local %uids live in stack slots, whereas global ids live at
   global addresses that must be computed from a label.  Constants are
   immediately available, and the operand Null is the 64-bit 0 value.

     NOTE: two important facts about global identifiers:

     (1) You should use (Platform.mangle gid) to obtain a string
     suitable for naming a global label on your platform (OS X expects
     "_main" while linux expects "main").

     (2) 64-bit assembly labels are not allowed as immediate operands.
     That is, the X86 code: movq _gid %rax which looks like it should
     put the address denoted by _gid into %rax is not allowed.
     Instead, you need to compute an %rip-relative address using the
     leaq instruction:   leaq _gid(%rip) %rax.

   One strategy for compiling instruction operands is to use a
   designated register (or registers) for holding the values being
   manipulated by the LLVM IR instruction. You might find it useful to
   implement the following helper function, whose job is to generate
   the X86 instruction that moves an LLVM operand into a designated
   destination (usually a register).
*)
let compile_operand (ctxt:ctxt) (dest:X86.operand) : Ll.operand -> ins =
  function
  | Null     -> Asm.(Movq, [~$0; dest])
  | Const i  -> (Movq, [Imm (Lit i); dest])
  | Gid id   -> (Leaq, [Ind3 (Lbl (Platform.mangle id), Rip); dest])
  | Id id    -> (Movq, [lookup ctxt.layout id; dest])



(* compiling call  ---------------------------------------------------------- *)

(* You will probably find it helpful to implement a helper function that
   generates code for the LLVM IR call instruction.

   The code you generate should follow the x64 System V AMD64 ABI
   calling conventions, which places the first six 64-bit (or smaller)
   values in registers and pushes the rest onto the stack.  Note that,
   since all LLVM IR operands are 64-bit values, the first six
   operands will always be placed in registers.  (See the notes about
   compiling fdecl below.)

   [ NOTE: Don't forget to preserve caller-save registers (only if needed). ]

   [ NOTE: Remember, call can use labels as immediates! You shouldn't need to 
     perform any RIP-relative addressing for this one. ]

   [ NOTE: It is the caller's responsibility to clean up arguments pushed onto
     the stack, so you must free the stack space after the call returns. (But 
     see below about alignment.) ]

   [ NOTE: One important detail about the ABI besides the conventions is that, 
  at the time the [callq] instruction is invoked, %rsp *must* be 16-byte aligned.  
  However, because LLVM IR provides the Alloca instruction, which can dynamically
  allocate space on the stack, it is hard to know statically whether %rsp meets
  this alignment requirement.  Moroever: since, according to the calling 
  conventions, stack arguments numbered > 6 are pushed to the stack, we must take
  that into account when enforcing the alignment property.  

  We suggest that, for a first pass, you *ignore* %rsp alignment -- only a few of 
  the test cases rely on this behavior.  Once you have everything else working,
  you can enforce proper stack alignment at the call instructions by doing 
  these steps: 
    1. *before* pushing any arguments of the call to the stack, ensure that the
    %rsp is 16-byte aligned.  You can achieve that with the x86 instruction:
    `andq $-16, %rsp`  (which zeros out the lower 4 bits of %rsp, possibly 
    "allocating" unused padding space on the stack)

    2. if there are an *odd* number of arguments that will be pushed to the stack
    (which would break the 16-byte alignment because stack slots are 8 bytes),
    allocate an extra 8 bytes of padding on the stack. 
    
    3. follow the usual calling conventions - any stack arguments will still leave
    %rsp 16-byte aligned

    4. after the call returns, in addition to freeing up the stack slots used by
    arguments, if there were an odd number of slots, also free the extra padding. 
    
  ]
*)

let arg_reg : int -> (X86.operand) option = function
  | 0 -> Some (Reg Rdi)
  | 1 -> Some (Reg Rsi)
  | 2 -> Some (Reg Rdx)
  | 3 -> Some (Reg Rcx)
  | 4 -> Some (Reg R08)
  | 5 -> Some (Reg R09)
  | _ -> None

let compile_call ctxt fop args =
  let op_to_rax = compile_operand ctxt (Reg Rax) in

  (*
   To be fully compatible with the System V AMD64 ABI, the %rsp stack pointer
   must be 16-byte aligned upon a call instruction.  Failing to comply
   introduces an error when calling into C code (especially printf) that uses
   SSE instructions.  See the discussion here:
   https://github.com/Zdancewic/upenn-cis341/pull/51

   To properly align the stack before a call, we do two things:
     - align %rsp to a 16-byte boundary viar:
       `andq $-16 %rsp`
     - ensure the stack is aligned after pushing arguments numbered >6 by
       further allocating an extra 8 bytes if the number of stack args
       is odd. *)
  let num_stack_args = (List.length args) - 6 in  

  let align_stack_code =
    [Asm.(Andq, [~$(-16); ~%Rsp])] @
    if num_stack_args mod 2 = 1 (* odd number of arguments *)
    then Asm.[Subq, [imm_of_int 8; ~%Rsp]]
    else []
  in

  (* This code puts the arguments into their proper places according to 
     the calling convention.  Arguments numbered > 6 are pushed onto
     the stack. *)
  let arg_code =
    let (_, register_arg_code, stack_arg_code) =
      List.fold_left (fun (i, r, s) (_,op) ->
        let r, s = match arg_reg i with
          | Some reg -> r @ (op_to_rax op :: Asm.([Movq, [~%Rax; reg]])), s
          | None     -> r, (op_to_rax op :: Asm.([Pushq, [~%Rax]])) @ s
        in (i+1, r, s)
      ) (0, [], []) args
    in register_arg_code @ align_stack_code @ stack_arg_code
  in

  (* This generates the call address, perhaps loading it from an op *)
  let call_code, op = match fop with
    | Gid g -> [], Imm (Lbl (Platform.mangle g))
    | Id _ -> [op_to_rax fop], (Reg Rax)
    | _ -> failwith "call function operand was not a local or global id"
  in

  (* This code restores the stack after the call by (effectively)
     popping all the pushed stack arguments and deallocating the 8
     bytes of padding if that was needed for alignment.  *)
  let restore_stack_code = 
    (if num_stack_args > 0 then 
       let bytes = 8 * (num_stack_args + (num_stack_args mod 2)) in
       Asm.[Addq, [imm_of_int bytes; ~%Rsp]]
     else [])
  in
  arg_code @ call_code @ [X86.Callq, [op]] @ restore_stack_code


(* compiling getelementptr (gep)  ------------------------------------------- *)

(* The getelementptr instruction computes an address by indexing into
   a datastructure, following a path of offsets.  It computes the
   address based on the size of the data, which is dictated by the
   data's type.

   To compile getelementptr, you must generate x86 code that performs
   the appropriate arithmetic calculations.
*)

(* [size_ty] maps an LLVMlite type to a size in bytes.
    (needed for getelementptr)

   - the size of a struct is the sum of the sizes of each component
   - the size of an array of t's with n elements is n * the size of t
   - all pointers, I1, and I64 are 8 bytes
   - the size of a named type is the size of its definition

   - Void, i8, and functions have undefined sizes according to LLVMlite.
     Your function should simply return 0 in those cases
*)
let rec size_ty (tdecls:(tid * ty) list) (t:Ll.ty) : int =
  begin match t with
    | Void | I8 | Fun _ -> 0
    | I1 | I64 | Ptr _ -> 8 (* Target 64-bit only subset of X86 *)
    | Struct ts -> List.fold_left (fun acc t -> acc + (size_ty tdecls t)) 0 ts
    | Array (n, t) -> n * (size_ty tdecls t)
    | Namedt id -> size_ty tdecls (lookup tdecls id)
  end

(* Compute the size of the offset (in bytes) of the nth element of a region
   of memory whose types are given by the list. Also returns the nth type. *)
let index_into tdecls (ts:ty list) (n:int) : int * ty =
  let rec loop ts n acc =
    begin match (ts, n) with
      | (u::_, 0) -> (acc, u)
      | (u::us, n) -> loop us (n-1) (acc + (size_ty tdecls u))
      | _ -> failwith "index_into encountered bogus index"
    end
  in loop ts n 0

(* Puts the address computed by a gep computation into %rax. On 64-bit x86, the
   getelementptr instruction supports only i64 indices. Moreover, the first
   index must be exactly 0l. Subsequent indices are interpreted as offsets whose
   size is determined by the type of the op pointer.

   LLVM allows non-constant indices only into arrays, whose element sizes are
   known statically *)
(* Generates code that computes a pointer value.

   1. op must be of pointer type: t*

   2. the value of op is the base address of the calculation

   3. the first index in the path is treated as the index into an array
     of elements of type t located at the base address

   4. subsequent indices are interpreted according to the type t:

     - if t is a struct, the index must be a constant n and it
       picks out the n'th element of the struct. [ NOTE: the offset
       within the struct of the n'th element is determined by the
       sizes of the types of the previous elements ]

     - if t is an array, the index can be any operand, and its
       value determines the offset within the array.

     - if t is any other type, the path is invalid

   5. if the index is valid, the remainder of the path is computed as
      in (4), but relative to the type f the sub-element picked out
      by the path so far
*)
let compile_gep (ctxt:ctxt) (op : Ll.ty * Ll.operand) (path: Ll.operand list) : ins list =
  let op_to_rax = compile_operand ctxt (Reg Rax) in
  let rec effective_type = function
    | Namedt id -> effective_type @@ lookup ctxt.tdecls id
    | t -> t
  in
  let rec loop ty path code =
    match (ty, path) with
    | (_, []) -> List.rev code

    | (Struct ts, Const n::rest) ->
       let (offset, u) = index_into ctxt.tdecls ts (Int64.to_int n) in
       loop u rest @@ Asm.(Addq, [~$offset; ~%Rax])::code

    | (Array(_, u), Const n::rest) ->
       (* Statically calculate the offset *)
       let offset = (size_ty ctxt.tdecls u) * (Int64.to_int n) in
       loop u rest @@ Asm.(Addq, [~$offset; ~%Rax])::code

    | (Array(_, u), offset_op::rest) ->
       loop u rest @@
       Asm.([ Addq, [~%Rcx; ~%Rax]
           ; Imulq, [imm_of_int @@ size_ty ctxt.tdecls u; ~%Rax] ])
       @ (op_to_rax offset_op) ::
         Asm.(Movq, [~%Rax; ~%Rcx])
         :: code

    | (Namedt t, p) -> loop (lookup ctxt.tdecls t) p code

    | _ -> failwith "compile_gep encountered unsupported getelementptr data" in

  match (effective_type @@ fst op, snd op) with
  | (Ptr t, op) -> loop (Array(0, t)) path [op_to_rax op]
  | _ -> failwith "compile_gep got incorrect parameters"



(* compiling instructions  -------------------------------------------------- *)

(* The result of compiling a single LLVM instruction might be many x86
   instructions.  We have not determined the structure of this code
   for you. Some of the instructions require only a couple of assembly
   instructions, while others require more.  We have suggested that
   you need at least compile_operand, compile_call, and compile_gep
   helpers; you may introduce more as you see fit.

   Here are a few notes:

   - Icmp:  the Setb instruction may be of use.  Depending on how you
     compile Cbr, you may want to ensure that the value produced by
     Icmp is exactly 0 or 1.

   - Load & Store: these need to dereference the pointers. Const and
     Null operands aren't valid pointers.  Don't forget to
     Platform.mangle the global identifier.

   - Alloca: needs to return a pointer into the stack

   - Bitcast: does nothing interesting at the assembly level
*)
let compile_insn (ctxt:ctxt) ((uid:uid), (i:Ll.insn)) : X86.ins list =
  let op_to = compile_operand ctxt in
  let op_to_rax = op_to (Reg Rax) in (* Move the value of op into rax *)
  let op_to_rcx = op_to (Reg Rcx) in (* Move the value of op into rax *)
  let dst = lookup ctxt.layout uid in
  match i with
  | Binop (bop, t, op1, op2) ->
    if t <> I64 then failwith "Binop applied to non-i64 args" else ();
    let bin op =
      (op_to_rax op1) ::
      (op_to_rcx op2) ::
      Asm.([ op, [~%Rcx; ~%Rax]
          ; Movq, [~%Rax; dst] ])
    in
    begin match bop with
     | Ll.Add ->  bin Addq
     | Ll.Sub ->  bin Subq
     | Ll.Mul ->  bin Imulq
     | Ll.Shl ->  bin Shlq
     | Ll.Lshr -> bin Shrq
     | Ll.Ashr -> bin Sarq
     | Ll.And ->  bin Andq
     | Ll.Or ->   bin Orq
     | Ll.Xor ->  bin Xorq
    end

  (* Alloca instructions allocate fresh stack space and
     move the address of the newly allocated storage into the
     destination uid.   *)
  | Alloca (t) ->
     let sz = size_ty ctxt.tdecls t in
     if sz <> 8 then failwith "Alloca called on non-64-bit value" else ();
     Asm.([ Subq, [imm_of_int sz; ~%Rsp]
          ; Movq, [~%Rsp; dst] ])

  (* Load dereferences the pointer value stored in a local.
     Global and constant pointers don't need indirection. *)
  | Load (_t, op) -> (op_to_rax op) :: Asm.([ Movq, [Ind2 Rax; ~%Rcx]
                                            ; Movq, [~%Rcx; dst] ])

  (* Store also needs to dereference the destination pointer if it's a global *)
  | Store (_, src, (Id _ as dest)) ->
    (op_to_rcx src) ::
    (op_to_rax dest) :: Asm.([Movq, [~%Rcx; Ind2 Rax]])
  | Store (_, src, Gid gid) ->
    (op_to_rax src) :: Asm.([Movq, [~%Rax; Ind3 (Lbl (Platform.mangle gid), Rip)]])
  | Store (_, _, _) -> failwith "store destination was not a local or global id"

  (* Treat LL i1 values as quadwords, so zero-out the rest of the bits *)
  | Icmp (cnd, _, op1, op2) -> (op_to_rax op1) ::
                               (op_to_rcx op2) ::
                               Asm.([ Cmpq, [~%Rcx; ~%Rax]
                                    ; (Set (compile_cnd cnd)), [dst]
                                    ; Andq, [imm_of_int 1; dst] ])

  | Call(ret_ty, fop, args) ->
    let code = compile_call ctxt fop args in
    code @
    (match ret_ty with
     | Void -> []
     | _ ->  Asm.([Movq, [~%Rax; dst]]))

  (* Bitcast is effectively just a Mov at the assembly level *)
  | Bitcast (_, op, _) -> (op_to_rax op) :: Asm.([Movq, [~%Rax; dst]])

  (* Defer to the helper function to compute the pointer value *)
  | Gep (t, op, path) ->
    let code = compile_gep ctxt (t, op) path in
    code @ Asm.([ Movq, [~%Rax; dst] ])



(* compiling terminators  --------------------------------------------------- *)

(* prefix the function name [fn] to a label to ensure that the X86 labels are 
   globally unique . *)
let mk_lbl (fn:string) (l:string) = fn ^ "." ^ l

(* Compile block terminators is not too difficult:

   - Ret should properly exit the function: freeing stack space,
     restoring the value of %rbp, and putting the return value (if
     any) in %rax.

   - Br should jump

   - Cbr branch should treat its operand as a boolean conditional

   [fn] - the name of the function containing this terminator
*)
let compile_terminator (fn:string) (ctxt:ctxt) (t:Ll.terminator) : ins list =
  let epilogue = Asm.([ Movq, [~%Rbp; ~%Rsp]
                     ; Popq, [~%Rbp]
                     ; Retq, []])
  in match t with
    | Ll.Ret (_, None) -> epilogue
    | Ll.Ret (_, Some o) -> (compile_operand ctxt (Reg Rax) o) :: epilogue
    | Ll.Br l -> Asm.([ Jmp, [~$$(mk_lbl fn l)] ])
    | Ll.Cbr (o, l1, l2) -> (compile_operand ctxt (Reg Rax) o)
                         :: Asm.([ Cmpq, [~$0; ~%Rax]
                                ; J (X86.Neq) , [~$$(mk_lbl fn l1)]
                                ; Jmp, [~$$(mk_lbl fn l2)]
                                ])


(* compiling blocks --------------------------------------------------------- *)

(* We have left this helper function here for you to complete. 
   [fn] - the name of the function containing this block
   [ctxt] - the current context
   [blk]  - LLVM IR code for the block
*)
let compile_block (fn:string) (ctxt:ctxt) (blk:Ll.block) : ins list =
  let insns = List.map (compile_insn ctxt) blk.insns |> List.flatten in
  let term = compile_terminator fn ctxt (snd blk.term) in
  insns @ term

let compile_lbl_block fn lbl ctxt blk : elem =
  Asm.text (mk_lbl fn lbl) (compile_block fn ctxt blk)



(* compile_fdecl ------------------------------------------------------------ *)
let rbp_offset n = Ind3 (Lit (Int64.of_int @@ 8 * n), Rbp)

(* Complete this helper function, which computes the location of the nth incoming
   function argument: either in a register or relative to %rbp,
   according to the calling conventions. We will test this function as part of
   the hidden test cases.

   You might find it useful for compile_fdecl.

   [ NOTE: the first six arguments are numbered 0 .. 5 ]
*)
let arg_loc (n : int) : operand =
  begin match arg_reg n with
    | Some op -> op
    | None -> rbp_offset (n-4)
  end


(* We suggest that you create a helper function that computes the
   stack layout for a given function declaration.

   - each function argument should be copied into a stack slot
   - in this (inefficient) compilation strategy, each local id
     is also stored as a stack slot.
   - see the discussion about locals

*)
let stack_layout (args : uid list) ((block, lbled_blocks):cfg) : layout =
  let lbled_block_isns = List.map (fun (_, blk) -> blk.insns) lbled_blocks in
  let cfg_uids = List.map fst (block.insns @ (List.flatten lbled_block_isns)) in
  List.mapi (fun i uid -> (uid, rbp_offset (-i - 1))) (args @ cfg_uids)

(* The code for the entry-point of a function must do several things:

   - since our simple compiler maps local %uids to stack slots,
     compiling the control-flow-graph body of an fdecl requires us to
     compute the layout (see the discussion of locals and layout)

   - the function code should also comply with the calling
     conventions, typically by moving arguments out of the parameter
     registers (or stack slots) into local storage space.  For our
     simple compilation strategy, that local storage space should be
     in the stack. (So the function parameters can also be accounted
     for in the layout.)

   - the function entry code should allocate the stack storage needed
     to hold all of the local stack slots.
*)
let compile_fdecl (tdecls:(tid * ty) list) (name:string) ({ f_param; f_cfg; _ }:fdecl) : prog =
  let entry_name = (Platform.mangle name) in
  let layout = stack_layout f_param f_cfg in
  let init_arg_code =
    (List.mapi (fun i uid -> Asm.([ Movq, [arg_loc i; ~%Rax]
                                ; Movq, [~%Rax; lookup layout uid] ]) )
      f_param) |> List.flatten
  in
  let ctxt = { tdecls; layout } in
  let tmpsize = 8 * (List.length layout) in

  let prologue = Asm.([ Pushq, [~%Rbp]
                     ; Movq, [~%Rsp; ~%Rbp]
                     ; Subq, [~$tmpsize; ~%Rsp] ])
                   @ init_arg_code
  in
  let (entry, body) = f_cfg in
  let entry_insns = compile_block name ctxt entry in
  (Asm.gtext entry_name @@ prologue @ entry_insns) ::
  (List.map (fun (lbl, blk) -> compile_lbl_block name lbl ctxt blk) body)



(* compile_gdecl ------------------------------------------------------------ *)
(* Compile a global value into an X86 global data declaration and map
   a global uid to its associated X86 label.
*)
let rec compile_ginit : ginit -> X86.data list = function
  | GNull     -> [Quad (Lit 0L)]
  | GGid gid  -> [Quad (Lbl (Platform.mangle gid))]
  | GInt c    -> [Quad (Lit c)]
  | GString s -> [Asciz s]
  | GArray gs | GStruct gs -> List.map compile_gdecl gs |> List.flatten
  | GBitcast (_t1,g,_t2) -> compile_ginit g

and compile_gdecl (_, g) = compile_ginit g


(* compile_prog ------------------------------------------------------------- *)
let compile_prog {tdecls; gdecls; fdecls; _} : X86.prog =
  let g = fun (lbl, gdecl) -> Asm.data (Platform.mangle lbl) (compile_gdecl gdecl) in
  let f = fun (name, fdecl) -> compile_fdecl tdecls name fdecl in
  (List.map g gdecls) @ (List.map f fdecls |> List.flatten)