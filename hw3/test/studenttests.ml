open Util.Assert
open Gradedtests

(* These tests are provided by you. You do not need to submit this file. *)

(* You should also add additional test cases here to help you   *)
(* debug your program.                                          *)

let provided_tests : suite =
  [
    GradedTest ("Example", 1, executed [ ("llprograms/example-test.ll", 1L) ]);
    GradedTest ("student test", 1, executed [ ("llprograms/test_case.ll", 3L) ]);
    GradedTest
      ( "test_selection_sort",
        1,
        executed [ ("llprograms/selection_sort.ll", 0L) ] );
    GradedTest
      ( "Weighted Average w/ Integer Division",
        1,
        executed [ ("llprograms/weighted_average.ll", 55L) ] );
    GradedTest
      ("Matrix Determinant", 1, executed [ ("llprograms/determinant.ll", 0L) ]);
    GradedTest
      ("goofy array sum", 1, executed [ ("llprograms/array_loop.ll", 215L) ]);
    GradedTest ("Triu test", 1, executed [ ("llprograms/triu.ll", 9L) ]);
    GradedTest ("TwoSum", 1, executed [ ("llprograms/twosum.ll", 4L) ]);
    GradedTest
      ( "points manhattan sum",
        1,
        executed [ ("llprograms/points_manhattan_sum.ll", 47L) ] );
    GradedTest
      ("inversion count", 1, executed [ ("llprograms/inversion_count.ll", 94L) ]);
    GradedTest
      ( "Check Orthogonal",
        1,
        executed [ ("llprograms/check_orthogonal.ll", 1L) ] );
    GradedTest
      ("rotate array", 1, executed [ ("llprograms/rotate_array.ll", 3L) ]);
    GradedTest
      ( "Identical Binary Trees",
        1,
        executed [ ("llprograms/identical_binary_trees.ll", 1L) ] );
    GradedTest
      ("inorder traversal", 1, executed [ ("llprograms/inorder.ll", 0L) ]);
    (* GradedTest
      ("Fletcher16 checksum", 1, executed [ ("llprograms/fletcher.ll", 19995L) ]); *)
    GradedTest
      ( "count absolute repeated values",
        1,
        executed [ ("llprograms/count_abs_repeats.ll", 6L) ] );
    GradedTest
      ( "Collinear Points",
        3,
        executed
          [
            ("llprograms/collinear_points_basic.ll", 1L);
            ("llprograms/collinear_points_no_collinear.ll", 0L);
            ("llprograms/collinear_points_mega_numbers.ll", 1L);
          ] );
    GradedTest ("RecSum2D", 1, executed [ ("llprograms/rec-sum2d.ll", 32L) ]);
    GradedTest
      ( "Karatsuba",
        10,
        List.map
          (fun (fn, a, b, d) ->
            let a_str = Int64.to_string a in
            let b_str = Int64.to_string b in
            let d_str = Int64.to_string d in
            let expected = Int64.mul a b in
            let expected_str = Int64.to_string expected in
            let args =
              String.concat " " [ a_str; b_str; d_str; expected_str ]
            in
            (fn ^ ":" ^ args, assert_eqf (fun () -> exec_e2e_file fn args) 0L))
          [
            ("llprograms/karatsuba.ll", 0L, 123456789L, 3L);
            ("llprograms/karatsuba.ll", 987654321L, 0L, 3L);
            ("llprograms/karatsuba.ll", 1L, 81985529216486895L, 3L);
            ("llprograms/karatsuba.ll", -1L, 42L, 3L);
            ("llprograms/karatsuba.ll", -1L, -1L, 3L);
            ("llprograms/karatsuba.ll", 4294967296L, 4294967296L, 3L);
            ("llprograms/karatsuba.ll", 4294967295L, 4294967295L, 3L);
            ("llprograms/karatsuba.ll", -4294967296L, 3L, 3L);
            ("llprograms/karatsuba.ll", 65536L, 65536L, 3L);
            ("llprograms/karatsuba.ll", -9223372036854775808L, 2L, 3L);
          ] );
    GradedTest
      ("Heap Property Test", 1, executed [ ("llprograms/heap_property.ll", 1L) ]);
    (* GradedTest
      ( "Sum of even elements in array",
        1,
        executed [ ("llprograms/test.ll", 20L) ] ); *)
    GradedTest
      ( "Ultra comprehensive LLVMlite tests (10)",
        10,
        executed
          [
            ("llprograms/mega_arith_flow.ll", 166L);
            ("llprograms/arrays_structs_gep_combo.ll", 144L);
            ("llprograms/call_convention_mix.ll", 88L);
            ("llprograms/alloca_aliasing_loops.ll", 67L);
            ("llprograms/globals_bitcast_ptrgames.ll", 22L);
            ("llprograms/gep_dynamic_and_named.ll", 56L);
            ("llprograms/shifts_edge_wrapping.ll", 255L);
            ("llprograms/compare_chain_control.ll", 73L);
            ("llprograms/recursion_arrays_calls.ll", 91L);
            ("llprograms/integrator_everything.ll", 44L);
          ] );
    GradedTest
      ( "test_selection_sort",
        1,
        executed [ ("llprograms/selection_sort.ll", 0L) ] );
    (* GradedTest("load size > 8", 1, executed [ "llprograms/load_struct.ll", 3L]);
    GradedTest("return size > 8", 1, executed [ "llprograms/return_struct.ll", 6L]); *)
    GradedTest
      ("josh kaplan", 1, executed [ ("llprograms/closest_point.ll", 3L) ]);
    GradedTest
      ("nico fidalgo", 1, executed [ ("llprograms/matrix_sum.ll", 220L) ]);
    GradedTest
      ( "argloc+alignment stress",
        1,
        executed [ ("llprograms/argloc_alignment_stress.ll", 150L) ] );
    GradedTest
      ( "locals+alloca padded calls",
        1,
        executed [ ("llprograms/locals_alloca_padded_calls.ll", 111L) ] );
  ]
