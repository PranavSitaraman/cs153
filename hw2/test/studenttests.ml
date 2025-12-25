open Util.Assert
open X86
open Asm
open Simulator
open Gradedtests

(* You should also add additional test cases here to help you   *)
(* debug your program.                                          *)

(* NOTE: Your "submitted public test case" for Part III should be posted on Ed
*)

(*
   karatsuba(a, b, depth) = a*b (mod 2^64) via Karatsuba algorithm with maximum recursion depth
*)
let karatsuba (a : int64) (b : int64) (depth : int) =
  [
    gtext "main"
      [
        (Movq, [ Ind1 (Lbl "a"); ~%Rdi ]);
        (Movq, [ Ind1 (Lbl "b"); ~%Rsi ]);
        (Movq, [ Ind1 (Lbl "depth"); ~%Rdx ]);
        (Callq, [ ~$$"karat" ]);
        (Retq, []);
      ];
    (* Stack frame layout:
        [rsp+00] = a
        [rsp+08] = b
        [rsp+16] = depth
        [rsp+24] = a0 (low 32 bits of a)
        [rsp+32] = a1 (high 32 bits of a)
        [rsp+40] = b0 (low 32 bits of b)
        [rsp+48] = b1 (high 32 bits of b)
        [rsp+56] = z0 (karat(a0, b0, depth-1))
        [rsp+64] = z1 (karat(a1, b1, depth-1))
        [rsp+72] = scratch (unused)
    *)
    text "karat"
      [
        (Subq, [ ~$80; ~%Rsp ]);
        (* Save inputs *)
        (Movq, [ ~%Rdi; Ind2 Rsp ]);
        (Movq, [ ~%Rsi; Ind3 (Lit 8L, Rsp) ]);
        (Movq, [ ~%Rdx; Ind3 (Lit 16L, Rsp) ]);
        (* a == 0 *)
        (Cmpq, [ ~$0; ~%Rdi ]);
        (J Eq, [ ~$$"ret_zero" ]);
        (* b == 0 *)
        (Cmpq, [ ~$0; ~%Rsi ]);
        (J Eq, [ ~$$"ret_zero" ]);
        (* depth <= 0 *)
        (Cmpq, [ ~$0; ~%Rdx ]);
        (J Le, [ ~$$"base_mul" ]);
        (* Split a, b into unsigned halves *)

        (* a0 *)
        (Movq, [ ~%Rdi; ~%R08 ]);
        (Andq, [ ~$0xffffffff; ~%R08 ]);
        (Movq, [ ~%R08; Ind3 (Lit 24L, Rsp) ]);
        (* a1 *)
        (Movq, [ ~%Rdi; ~%R10 ]);
        (Shrq, [ ~$32; ~%R10 ]);
        (Movq, [ ~%R10; Ind3 (Lit 32L, Rsp) ]);
        (* b0 *)
        (Movq, [ ~%Rsi; ~%R09 ]);
        (Andq, [ ~$0xffffffff; ~%R09 ]);
        (Movq, [ ~%R09; Ind3 (Lit 40L, Rsp) ]);
        (* b1 *)
        (Movq, [ ~%Rsi; ~%R11 ]);
        (Shrq, [ ~$32; ~%R11 ]);
        (Movq, [ ~%R11; Ind3 (Lit 48L, Rsp) ]);
        (* z0 = karat(a0, b0, depth-1) *)
        (Movq, [ Ind3 (Lit 24L, Rsp); ~%Rdi ]);
        (* a0 *)
        (Movq, [ Ind3 (Lit 40L, Rsp); ~%Rsi ]);
        (* b0 *)
        (Movq, [ Ind3 (Lit 16L, Rsp); ~%Rdx ]);
        (Decq, [ ~%Rdx ]);
        (Callq, [ ~$$"karat" ]);
        (Movq, [ ~%Rax; Ind3 (Lit 56L, Rsp) ]);
        (* z1 = karat(a1, b1, depth-1) *)
        (Movq, [ Ind3 (Lit 32L, Rsp); ~%Rdi ]);
        (* a1 *)
        (Movq, [ Ind3 (Lit 48L, Rsp); ~%Rsi ]);
        (* b1 *)
        (Movq, [ Ind3 (Lit 16L, Rsp); ~%Rdx ]);
        (Decq, [ ~%Rdx ]);
        (Callq, [ ~$$"karat" ]);
        (Movq, [ ~%Rax; Ind3 (Lit 64L, Rsp) ]);
        (* t1 = a0 + a1 *)
        (Movq, [ Ind3 (Lit 24L, Rsp); ~%R12 ]);
        (Addq, [ Ind3 (Lit 32L, Rsp); ~%R12 ]);
        (* t2 = b0 + b1 *)
        (Movq, [ Ind3 (Lit 40L, Rsp); ~%R13 ]);
        (Addq, [ Ind3 (Lit 48L, Rsp); ~%R13 ]);
        (* z2 = karat(t1, t2, depth-1) *)
        (Movq, [ ~%R12; ~%Rdi ]);
        (Movq, [ ~%R13; ~%Rsi ]);
        (Movq, [ Ind3 (Lit 16L, Rsp); ~%Rdx ]);
        (Decq, [ ~%Rdx ]);
        (Callq, [ ~$$"karat" ]);
        (* z2 -= z0; z2 -= z1 *)
        (Subq, [ Ind3 (Lit 56L, Rsp); ~%Rax ]);
        (Subq, [ Ind3 (Lit 64L, Rsp); ~%Rax ]);
        (* res = (z2 << 32) + z0 (mod 2^64) *)
        (Movq, [ ~%Rax; ~%R14 ]);
        (Shlq, [ ~$32; ~%R14 ]);
        (Movq, [ Ind3 (Lit 56L, Rsp); ~%Rax ]);
        (Addq, [ ~%R14; ~%Rax ]);
        (Addq, [ ~$80; ~%Rsp ]);
        (Retq, []);
      ];
    text "ret_zero"
      [ (Xorq, [ ~%Rax; ~%Rax ]); (Addq, [ ~$80; ~%Rsp ]); (Retq, []) ];
    text "base_mul"
      [
        (Movq, [ ~%Rdi; ~%Rax ]);
        (Imulq, [ ~%Rsi; ~%Rax ]);
        (* low 64 bits of product *)
        (Addq, [ ~$80; ~%Rsp ]);
        (Retq, []);
      ];
    data "a" [ Quad (Lit a) ];
    data "b" [ Quad (Lit b) ];
    data "depth" [ Quad (Lit (Int64.of_int depth)) ];
  ]

let karatsuba_tests =
  [
    (* Zero multiplication *)
    ( "karat_1",
      program_test (karatsuba 0L 123456789L 3) (Int64.mul 0L 123456789L) );
    ( "karat_2",
      program_test (karatsuba 987654321L 0L 3) (Int64.mul 987654321L 0L) );
    (* One / negative-one multiplication *)
    ( "karat_3",
      program_test
        (karatsuba 1L 0x123456789ABCDEFL 3)
        (Int64.mul 1L 0x123456789ABCDEFL) );
    ("karat_4", program_test (karatsuba (-1L) 42L 3) (Int64.mul (-1L) 42L));
    ("karat_5", program_test (karatsuba (-1L) (-1L) 3) (Int64.mul (-1L) (-1L)));
    (* Large modular arithmetic *)
    ( "karat_6",
      program_test
        (karatsuba 0x0000000100000000L 0x0000000100000000L 3)
        (Int64.mul 0x0000000100000000L 0x0000000100000000L) );
    ( "karat_7",
      program_test
        (karatsuba 0x00000000FFFFFFFFL 0x00000000FFFFFFFFL 3)
        (Int64.mul 0x00000000FFFFFFFFL 0x00000000FFFFFFFFL) );
    ( "karat_8",
      program_test
        (karatsuba 0xFFFFFFFF00000000L 3L 3)
        (Int64.mul 0xFFFFFFFF00000000L 3L) );
    ( "karat_9",
      program_test (karatsuba 65536L 65536L 3) (Int64.mul 65536L 65536L) );
    ( "karat_10",
      program_test
        (karatsuba 0x8000000000000000L 2L 3)
        (Int64.mul 0x8000000000000000L 2L) );
  ]

let provided_tests : suite =
  [
    Test
      ( "Student-Provided Big Test for Part III: Score recorded as \
         PartIIITestCase",
        karatsuba_tests );
  ]
