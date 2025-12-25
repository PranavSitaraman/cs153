(* X86lite Simulator *)

(* See the documentation in the X86lite specification, available on the 
   course web pages, for a detailed explanation of the instruction
   semantics.
*)

open X86

(* simulator machine state -------------------------------------------------- *)

let mem_bot = 0x400000L (* lowest valid address *)
let mem_top = 0x410000L (* one past the last byte in memory *)
let mem_size = Int64.to_int (Int64.sub mem_top mem_bot)
let nregs = 17 (* including Rip *)
let ins_size = 8L (* assume we have a 8-byte encoding *)
let exit_addr = 0xfdeadL (* halt when m.regs(%rip) = exit_addr *)

(* Your simulator should raise this exception if it tries to read from or
   store to an address not within the valid address space. *)
exception X86lite_segfault

(* The simulator memory maps addresses to symbolic bytes.  Symbolic
   bytes are either actual data indicated by the Byte constructor or
   'symbolic instructions' that take up eight bytes for the purposes of
   layout.

   The symbolic bytes abstract away from the details of how
   instructions are represented in memory.  Each instruction takes
   exactly eight consecutive bytes, where the first byte InsB0 stores
   the actual instruction, and the next sevent bytes are InsFrag
   elements, which aren't valid data.

   For example, the two-instruction sequence:
        at&t syntax             ocaml syntax
      movq %rdi, (%rsp)       Movq,  [~%Rdi; Ind2 Rsp]
      decq %rdi               Decq,  [~%Rdi]

   is represented by the following elements of the mem array (starting
   at address 0x400000):

       0x400000 :  InsB0 (Movq,  [~%Rdi; Ind2 Rsp])
       0x400001 :  InsFrag
       0x400002 :  InsFrag
       0x400003 :  InsFrag
       0x400004 :  InsFrag
       0x400005 :  InsFrag
       0x400006 :  InsFrag
       0x400007 :  InsFrag
       0x400008 :  InsB0 (Decq,  [~%Rdi])
       0x40000A :  InsFrag
       0x40000B :  InsFrag
       0x40000C :  InsFrag
       0x40000D :  InsFrag
       0x40000E :  InsFrag
       0x40000F :  InsFrag
       0x400010 :  InsFrag
*)
type sbyte =
  | InsB0 of ins (* 1st byte of an instruction *)
  | InsFrag (* 2nd - 8th bytes of an instruction *)
  | Byte of char (* non-instruction byte *)

(* memory maps addresses to symbolic bytes *)
type mem = sbyte array

(* Flags for condition codes *)
type flags = { mutable fo : bool; mutable fs : bool; mutable fz : bool }

(* Register files *)
type regs = int64 array

(* Complete machine state *)
type mach = { flags : flags; regs : regs; mem : mem }

(* simulator helper functions ----------------------------------------------- *)

(* The index of a register in the regs array *)
let rind : reg -> int = function
  | Rip -> 16
  | Rax -> 0
  | Rbx -> 1
  | Rcx -> 2
  | Rdx -> 3
  | Rsi -> 4
  | Rdi -> 5
  | Rbp -> 6
  | Rsp -> 7
  | R08 -> 8
  | R09 -> 9
  | R10 -> 10
  | R11 -> 11
  | R12 -> 12
  | R13 -> 13
  | R14 -> 14
  | R15 -> 15

(* Helper functions for reading/writing sbytes *)

(* Convert an int64 to its sbyte representation *)
let sbytes_of_int64 (i : int64) : sbyte list =
  let open Char in
  let open Int64 in
  List.map
    (fun n -> Byte (shift_right i n |> logand 0xffL |> to_int |> chr))
    [ 0; 8; 16; 24; 32; 40; 48; 56 ]

(* Convert an sbyte representation to an int64 *)
let int64_of_sbytes (bs : sbyte list) : int64 =
  let open Char in
  let open Int64 in
  let f b i =
    match b with
    | Byte c -> logor (shift_left i 8) (c |> code |> of_int)
    | _ -> 0L
  in
  List.fold_right f bs 0L

(* Convert a string to its sbyte representation *)
let sbytes_of_string (s : string) : sbyte list =
  let rec loop acc = function
    | i when i < 0 -> acc
    | i -> loop (Byte s.[i] :: acc) (pred i)
  in
  loop [ Byte '\x00' ] @@ (String.length s - 1)

(* Serialize an instruction to sbytes *)
let sbytes_of_ins ((op, args) : ins) : sbyte list =
  let check = function
    | Imm (Lbl _) | Ind1 (Lbl _) | Ind3 (Lbl _, _) ->
        invalid_arg "sbytes_of_ins: tried to serialize a label!"
    | _ -> ()
  in
  List.iter check args;
  [
    InsB0 (op, args);
    InsFrag;
    InsFrag;
    InsFrag;
    InsFrag;
    InsFrag;
    InsFrag;
    InsFrag;
  ]

(* Serialize a data element to sbytes *)
let sbytes_of_data : data -> sbyte list = function
  | Quad (Lit i) -> sbytes_of_int64 i
  | Asciz s -> sbytes_of_string s
  | Quad (Lbl _) -> invalid_arg "sbytes_of_data: tried to serialize a label!"

(* It might be useful to toggle printing of intermediate states of your 
   simulator. Our implementation uses this mutable flag to turn on/off
   printing.  For instance, you might write something like:

     [if !debug_simulator then print_endline @@ string_of_ins u; ...]

*)
let debug_simulator = ref false

(* Interpret a condition code with respect to the given flags. *)
let interp_cnd { fo; fs; fz } : cnd -> bool =
 fun x ->
  match x with
  | Eq -> fz
  | Neq -> not fz
  | Gt -> not (fs <> fo || fz)
  | Ge -> not (fs <> fo)
  | Lt -> fs <> fo
  | Le -> fs <> fo || fz

(* Maps an X86lite address into Some OCaml array index,
   or None if the address is not within the legal address space. *)
let map_addr (addr : quad) : int option =
  if addr < mem_bot || addr >= mem_top then None
  else Some (Int64.to_int addr - Int64.to_int mem_bot)

(* Memory accesses*)
let mem_read (m : mach) (addr : quad) : quad =
  let idx =
    match map_addr addr with Some i -> i | None -> raise X86lite_segfault
  in
  if idx + Int64.to_int ins_size > Array.length m.mem then
    raise X86lite_segfault;
  int64_of_sbytes (Array.to_list (Array.sub m.mem idx (Int64.to_int ins_size)))

let mem_write (m : mach) (addr : quad) (value : quad) : unit =
  let idx =
    match map_addr addr with Some i -> i | None -> raise X86lite_segfault
  in
  if idx + Int64.to_int ins_size > Array.length m.mem then
    raise X86lite_segfault;
  Array.blit
    (Array.of_list (sbytes_of_int64 value))
    0 m.mem idx (Int64.to_int ins_size)

(* Operand interpretation following X86lite addressing modes *)
let effective_addr (m : mach) : operand -> quad = function
  | Ind1 (Lit addr) -> addr
  | Ind2 r -> m.regs.(rind r)
  | Ind3 (Lit disp, r) -> Int64.add disp m.regs.(rind r)
  | _ -> invalid_arg "Invalid indirect operand"

let operand_value (m : mach) : operand -> quad = function
  | Imm (Lit i) -> i
  | Reg r -> m.regs.(rind r)
  | op -> mem_read m (effective_addr m op)

let set_operand (m : mach) (op : operand) (value : quad) : unit =
  match op with
  | Reg r -> m.regs.(rind r) <- value
  | op -> mem_write m (effective_addr m op) value

(* Set condition flags *)
let update_flags (m : mach) (result : quad) (overflow : bool) : unit =
  m.flags.fz <- result = 0L;
  m.flags.fs <- result < 0L;
  m.flags.fo <- overflow

type shift_kind = Sar | Shl | Shr

(* X86lite instruction execution *)
let rec inter_instruction (m : mach) (instruction : ins) : unit =
  let exec_unary_arith op dst =
    let result = op (operand_value m dst) in
    set_operand m dst result.Int64_overflow.value;
    update_flags m result.Int64_overflow.value result.Int64_overflow.overflow
  in

  let exec_binary_arith op src dst =
    let src_val = operand_value m src in
    let dst_val = operand_value m dst in
    let result = op dst_val src_val in
    set_operand m dst result.Int64_overflow.value;
    update_flags m result.Int64_overflow.value result.Int64_overflow.overflow
  in

  let exec_logic op src dst =
    let result = op (operand_value m dst) (operand_value m src) in
    set_operand m dst result;
    update_flags m result false (* Always clear OF *)
  in

  let exec_shift shift_fn amt dst =
    (* Prevent undefined shift amount *)
    let shift_amount = Int64.to_int (Int64.logand (operand_value m amt) 63L) in
    let original_value = operand_value m dst in
    if shift_amount <> 0 then (
      let result =
        match shift_fn with
        | Sar -> Int64.shift_right original_value shift_amount
        | Shl -> Int64.shift_left original_value shift_amount
        | Shr -> Int64.shift_right_logical original_value shift_amount
      in
      set_operand m dst result;
      update_flags m result m.flags.fo;
      (* Special flag handling for shift of 1 *)
      if shift_amount = 1 then
        match shift_fn with
        | Sar -> m.flags.fo <- false
        | Shl ->
            let msb = Int64.shift_right original_value 63 in
            let msb_minus_1 = Int64.shift_right original_value 62 in
            m.flags.fo <- Int64.logand msb 1L <> Int64.logand msb_minus_1 1L
        | Shr -> m.flags.fo <- Int64.shift_right original_value 63 <> 0L)
  in

  (* Stack operations *)
  let push value =
    m.regs.(rind Rsp) <- Int64.sub m.regs.(rind Rsp) ins_size;
    mem_write m m.regs.(rind Rsp) value
  in

  let pop () =
    let value = mem_read m m.regs.(rind Rsp) in
    m.regs.(rind Rsp) <- Int64.add m.regs.(rind Rsp) ins_size;
    value
  in

  match instruction with
  (* Arithmetic instructions *)
  | Negq, [ dst ] -> exec_unary_arith Int64_overflow.neg dst
  | Incq, [ dst ] -> exec_unary_arith Int64_overflow.succ dst
  | Decq, [ dst ] -> exec_unary_arith Int64_overflow.pred dst
  | Addq, [ src; dst ] -> exec_binary_arith Int64_overflow.add src dst
  | Subq, [ src; dst ] -> exec_binary_arith Int64_overflow.sub src dst
  | Imulq, [ src; dst ] ->
      let result =
        Int64_overflow.mul (operand_value m dst) (operand_value m src)
      in
      set_operand m dst result.Int64_overflow.value;
      m.flags.fo <- result.Int64_overflow.overflow
  (* Logic instructions *)
  | Notq, [ dst ] -> set_operand m dst (Int64.lognot (operand_value m dst))
  | Andq, [ src; dst ] -> exec_logic Int64.logand src dst
  | Orq, [ src; dst ] -> exec_logic Int64.logor src dst
  | Xorq, [ src; dst ] -> exec_logic Int64.logxor src dst
  (* Bit manipulation *)
  | Sarq, [ amt; dst ] -> exec_shift Sar amt dst
  | Shlq, [ amt; dst ] -> exec_shift Shl amt dst
  | Shrq, [ amt; dst ] -> exec_shift Shr amt dst
  (* Conditional set *)
  | Set cc, [ dst ] -> (
      let byte_value = if interp_cnd m.flags cc then 1L else 0L in
      match dst with
      | Reg r ->
          let current = m.regs.(rind r) in
          let masked = Int64.logand current 0xFFFFFFFFFFFFFF00L in
          m.regs.(rind r) <- Int64.logor masked byte_value
      | _ ->
          let addr_idx =
            match map_addr (effective_addr m dst) with
            | Some i -> i
            | None -> raise X86lite_segfault
          in
          m.mem.(addr_idx) <- Byte (Char.chr (Int64.to_int byte_value)))
  (* Data movement *)
  | Leaq, [ src; dst ] -> set_operand m dst (effective_addr m src)
  | Movq, [ src; dst ] -> set_operand m dst (operand_value m src)
  | Pushq, [ src ] -> push (operand_value m src)
  | Popq, [ dst ] -> set_operand m dst (pop ())
  (* Control flow *)
  | Cmpq, [ src; dst ] ->
      let result =
        Int64_overflow.sub (operand_value m dst) (operand_value m src)
      in
      update_flags m result.Int64_overflow.value result.Int64_overflow.overflow
  | Jmp, [ src ] -> m.regs.(rind Rip) <- operand_value m src
  | Callq, [ src ] ->
      push (Int64.add m.regs.(rind Rip) ins_size);
      m.regs.(rind Rip) <- operand_value m src
  | Retq, [] -> m.regs.(rind Rip) <- pop ()
  | J cc, [ src ] ->
      if interp_cnd m.flags cc then m.regs.(rind Rip) <- operand_value m src
  | _ -> invalid_arg "Unrecognized instruction"

(* Simulates one step of the machine:
    - fetch the instruction at %rip
    - compute the source and/or destination information from the operands
    - simulate the instruction semantics
    - update the registers and/or memory appropriately
    - set the condition flags
*)
let step (m : mach) : unit =
  let instruction_pointer = m.regs.(rind Rip) in

  (* Fetch instruction from memory *)
  let memory_index =
    match map_addr instruction_pointer with
    | Some idx -> idx
    | None -> raise X86lite_segfault
  in

  match m.mem.(memory_index) with
  | InsB0 instruction ->
      (* Execute the instruction *)
      inter_instruction m instruction;

      (* Advance instruction pointer if not modified by control flow *)
      if
        m.regs.(rind Rip) = instruction_pointer
        && instruction_pointer <> exit_addr
      then m.regs.(rind Rip) <- Int64.add instruction_pointer ins_size
  | InsFrag | Byte _ -> raise X86lite_segfault

(* Runs the machine until the rip register reaches a designated
   memory address. Returns the contents of %rax when the 
   machine halts. *)
let run (m : mach) : int64 =
  while m.regs.(rind Rip) <> exit_addr do
    step m
  done;
  m.regs.(rind Rax)

(* A representation of the executable *)
type exec = {
  entry : quad; (* address of the entry point *)
  text_pos : quad; (* starting address of the code *)
  data_pos : quad; (* starting address of the data *)
  text_seg : sbyte list (* contents of the text segment *);
  data_seg : sbyte list (* contents of the data segment *);
}

(* Assemble should raise this when a label is used but not defined *)
exception Undefined_sym of lbl

(* Assemble should raise this when a label is defined more than once *)
exception Redefined_sym of lbl

(* Convert an X86 program into an object file:
   - separate the text and data segments
   - compute the size of each segment
      Note: the size of an Asciz string section is (1 + the string length)
            due to the null terminator

   - resolve the labels to concrete addresses and 'patch' the instructions to 
     replace Lbl values with the corresponding Imm values.

   - the text segment starts at the lowest address
   - the data segment starts after the text segment

  HINT: List.fold_left and List.fold_right are your friends.
 *)
let assemble (p : prog) : exec =
  let symbol_table = Hashtbl.create 32 in
  let current_address = ref mem_bot in
  let entry_point = ref None in

  (* Separate elements by type *)
  let text_elements, data_elements =
    List.partition (function { asm = Text _; _ } -> true | _ -> false) p
  in

  let data_size = function
    | Asciz s -> String.length s + 1 (* +1 for terminator *)
    | Quad _ -> Int64.to_int ins_size
  in

  let add_symbol elem =
    (* Check for duplicate symbols *)
    if Hashtbl.mem symbol_table elem.lbl then raise (Redefined_sym elem.lbl);

    (* Add symbol at current address *)
    Hashtbl.add symbol_table elem.lbl !current_address;

    if elem.lbl = "main" then entry_point := Some !current_address;

    (* Advance based on size *)
    match elem.asm with
    | Text instructions ->
        let instruction_count = List.length instructions in
        current_address :=
          Int64.add !current_address
            (Int64.mul (Int64.of_int instruction_count) ins_size)
    | Data data_list ->
        List.iter
          (fun data_item ->
            let size = data_size data_item in
            current_address := Int64.add !current_address (Int64.of_int size))
          data_list
  in

  List.iter add_symbol text_elements;
  let data_position = !current_address in
  List.iter add_symbol data_elements;

  (* Find entry point *)
  let entry_address =
    match !entry_point with
    | Some addr -> addr
    | None -> raise (Undefined_sym "main")
  in

  let resolve_immediate = function
    | Lit value -> Lit value
    | Lbl label -> (
        try Lit (Hashtbl.find symbol_table label)
        with Not_found -> raise (Undefined_sym label))
  in

  let resolve_operand = function
    | Imm imm -> Imm (resolve_immediate imm)
    | Reg r -> Reg r
    | Ind1 imm -> Ind1 (resolve_immediate imm)
    | Ind2 r -> Ind2 r
    | Ind3 (imm, r) -> Ind3 (resolve_immediate imm, r)
  in

  (* Generate segments with resolved labels *)
  let generate_text_segment elements =
    List.fold_left
      (fun acc elem ->
        match elem.asm with
        | Text instructions ->
            List.fold_left
              (fun acc (opcode, operands) ->
                let resolved_instruction =
                  (opcode, List.map resolve_operand operands)
                in
                acc @ sbytes_of_ins resolved_instruction)
              acc instructions
        | Data _ -> acc (* Prevented by partitioning *))
      [] elements
  in

  let generate_data_segment elements =
    List.fold_left
      (fun acc elem ->
        match elem.asm with
        | Data data_list ->
            List.fold_left
              (fun acc data_item ->
                let resolved_data =
                  match data_item with
                  | Asciz s -> Asciz s
                  | Quad imm -> Quad (resolve_immediate imm)
                in
                acc @ sbytes_of_data resolved_data)
              acc data_list
        | Text _ -> acc (* Prevented by partitioning *))
      [] elements
  in

  {
    entry = entry_address;
    text_pos = mem_bot;
    data_pos = data_position;
    text_seg = generate_text_segment text_elements;
    data_seg = generate_data_segment data_elements;
  }

(* Convert an object file into an executable machine state. 
    - allocate the mem array
    - set up the memory state by writing the symbolic bytes to the 
      appropriate locations 
    - create the inital register state
      - initialize rip to the entry point address
      - initializes rsp to the last word in memory 
      - the other registers are initialized to 0
    - the condition code flags start as 'false'

  Hint: The Array.make, Array.blit, and Array.of_list library functions 
  may be of use.
*)
let load { entry; text_pos; data_pos; text_seg; data_seg } : mach =
  let memory = Array.make mem_size (Byte '\x00') in
  let registers = Array.make nregs 0L in

  (* Load a segment into memory at specified position *)
  let load_segment position segment =
    let start_index =
      match map_addr position with
      | Some idx -> idx
      | None -> invalid_arg "Invalid load position"
    in
    if start_index + List.length segment > Array.length memory then
      invalid_arg "Segment too large";
    List.iteri
      (fun offset sbyte -> memory.(start_index + offset) <- sbyte)
      segment
  in

  load_segment text_pos text_seg;
  load_segment data_pos data_seg;

  registers.(rind Rip) <- entry;
  registers.(rind Rsp) <- Int64.sub mem_top ins_size;

  (* Place exit code on stack *)
  let stack_top_address = Int64.sub mem_top ins_size in
  let stack_index =
    match map_addr stack_top_address with
    | Some idx -> idx
    | None -> invalid_arg "Invalid stack position"
  in
  let exit_bytes = sbytes_of_int64 exit_addr in
  List.iteri
    (fun offset sbyte -> memory.(stack_index + offset) <- sbyte)
    exit_bytes;

  let condition_flags = { fo = false; fs = false; fz = false } in

  { flags = condition_flags; regs = registers; mem = memory }
