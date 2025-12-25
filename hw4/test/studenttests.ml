open Util.Assert

(* You should add additional test cases here to help you   *)
(* debug your program.                                          *)

(* NOTE: Your "submitted public test case" should be
  posted on Ed. This file will not be submitted.
*)

let provided_tests : suite =
  [
    Test
      ( "Student Ed Posts",
        Gradedtests.executed_oat_file
          ([
             ("hw4programs/misc1.oat", " ", "253");
             ("hw4programs/return.oat", " ", "0");
             ("hw4programs/stock.oat", "", "60");
             ("hw4programs/multi_init_for.oat", "", "153");
             ("hw4programs/lis.oat", "", "70");
             ("hw4programs/astar.oat", "6,0,5", "11");
             (* ("hw4programs/matrix_mult.oat", "", "207"); *)
             ("hw4programs/binarygcd.oat", "", "10000");
             ("hw4programs/countpairs.oat", "", "26010220");
             ("hw4programs/trapwater.oat", "0,1,0,2,1,0,1,3,2,1,2,1", "6");
             ("hw4programs/trapwater.oat", "4,2,0,3,2,5", "9");
             ("hw4programs/trapwater.oat", "2,0,2", "2");
             ("hw4programs/trapwater.oat", "3,0,1,0,3", "8");
             ("hw4programs/trapwater.oat", "1,2,3,4", "0");
             ("hw4programs/trapwater.oat", "4,3,2,1", "0");
             ("hw4programs/trapwater.oat", "5", "0");
             ("hw4programs/trapwater.oat", "5,5", "0");
             ("hw4programs/right_triangles.oat", "4 0 0 0 1 1 0 1 1", "40");
             ("hw4programs/right_triangles.oat", "3 0 0 3 0 0 4", "10");
             ("hw4programs/right_triangles.oat", "3 0 0 2 0 1 2", "00");
             ("hw4programs/right_triangles.oat", "5 0 0 0 1 1 0 1 1 2 0", "70");
             ( "hw4programs/right_triangles.oat",
               "6 0 0 0 1 1 0 1 1 2 0 2 1",
               "140" );
             ("hw4programs/right_triangles.oat", "3 0 0 1 1 2 2", "00");
             ("hw4programs/right_triangles.oat", "4 0 0 3 0 0 4 10 10", "10");
             ("hw4programs/right_triangles.oat", "4 -1 -1 -1 0 0 -1 0 0", "40");
             ("hw4programs/right_triangles.oat", "5 0 0 1 0 0 1 1 1 2 3", "50");
             (* ( "hw4programs/strassen.oat",
               " ",
               "Matrix A:\n\
                2 0 1 3 \n\
                1 2 0 1 \n\
                0 1 2 0 \n\
                3 0 1 2 \n\n\
                Matrix B:\n\
                1 2 1 0 \n\
                0 1 2 1 \n\
                1 0 1 2 \n\
                2 1 0 1 \n\n\
                Using strassen:\n\
                9 7 3 5 \n\
                3 5 5 3 \n\
                2 1 4 5 \n\
                8 8 4 4 \n\n\
                Using naive:\n\
                9 7 3 5 \n\
                3 5 5 3 \n\
                2 1 4 5 \n\
                8 8 4 4 \n\n\
                strassen succeeded0" ); *)
             (* ("hw4programs/collinear_points.oat", "3 1 2 3 4 5 6 7 8 9", "10");
             ("hw4programs/collinear_points.oat", "3 0 1 2 1 2 4 3 5 6", "00");
             ( "hw4programs/collinear_points.oat",
               "5 999999 1000000 1000001 1234567 765432 1111111 777777 888888 \
                999999 314159 271828 161803 222210 333300 444490",
               "00" );
             ( "hw4programs/collinear_points.oat",
               "6 999999 1000000 1000001 800000 200000 500000 800412 199767 \
                500116 1234567 765432 1111111 800824 199534 500232 222210 \
                333300 444490",
               "10" );
             ( "hw4programs/collinear_points.oat",
               "10 999999 1000000 1000001 800000 200000 500000 1234567 765432 \
                1111111 2222222 3333333 4444444 800412 199767 500116 1313131 \
                2323232 999999 777777 888888 999999 314159 271828 161803 \
                800824 199534 500232 222210 333300 444490",
               "10" ); *)
             ("hw4programs/graph_connectivity.oat", "0,0,0,0", "1");
             ("hw4programs/graph_connectivity.oat", "0,1,1,0", "0");
             ( "hw4programs/graph_connectivity.oat",
               "0,1,0,0,0,0,1,0,0,0,0,1,1,0,0,0",
               "0" );
             ( "hw4programs/graph_connectivity.oat",
               "0,1,0,0,0,0,1,0,0,0,0,1,0,0,0,0",
               "1" );
             ("hw4programs/validparen.oat", "ab", "20");
             ("hw4programs/validparen.oat", "bababb", "40");
             ("hw4programs/validparen.oat", "abaabb", "60");
             ("hw4programs/validparen.oat", "aaaaa", "00");
             ("hw4programs/validparen.oat", "bbbb", "00");
             ("hw4programs/validparen.oat", "abaab", "20");
             ("hw4programs/validparen.oat", "ababbabbababaababb", "100");
             ("hw4programs/first_missing_pos.oat", "", "3 20");
             ( "hw4programs/maximal_rectangle.oat",
               "3 4 1 0 1 0 1 0 1 1 1 1 1 1",
               "40" );
             ( "hw4programs/maximal_rectangle.oat",
               "4 5 1 0 1 0 0 1 0 1 1 1 1 1 1 1 1 1 0 0 1 0",
               "60" );
             (* ("hw4programs/sudokuvalidity.oat", "1", "Valid!0");
             ( "hw4programs/sudokuvalidity.oat",
               "2",
               "Invalid: Row contains duplicates0" );
             ( "hw4programs/sudokuvalidity.oat",
               "3",
               "Invalid: Column contains duplicates0" );
             ( "hw4programs/sudokuvalidity.oat",
               "4",
               "Invalid: Cell contains duplicates0" );
             ("hw4programs/sudokuvalidity.oat", "5", "Valid!0");
             ( "hw4programs/sudokuvalidity.oat",
               "6",
               "Invalid: No such solution0" ); *)
             ("hw4programs/mediantwosortedarrays.oat", "3 2 1 2 3", "20");
             ("hw4programs/mediantwosortedarrays.oat", "5 2 1 3 2 4 7", "30");
             ("hw4programs/mediantwosortedarrays.oat", "6 3 1 3 5 2 4 6", "30");
             ("hw4programs/mediantwosortedarrays.oat", "4 2 1 2 3 4", "20");
             ("hw4programs/ccc00s4.oat", "100 3 33 66 1", "30");
             ("hw4programs/ccc00s4.oat", "101 3 50 21 20", "50");
             ("hw4programs/ccc00s4.oat", "100 8 54 19 70 69 33 27 91 77", "30");
             ( "hw4programs/ccc00s4.oat",
               "101 9 54 19 70 69 33 27 91 77 30",
               "40" );
             ( "hw4programs/ccc00s4.oat",
               "5280 32 54 19 70 69 33 27 91 77 30 47 64 17 94 49 98 75 22 87 \
                96 83 89 45 99 58 12 79 13 43 18 35 11 85",
               "540" );
             ("hw4programs/ccc00s4.oat", "101 1 2 4", "00");
             ( "hw4programs/nqueens.oat",
               " ",
               "10000000\n\
                00000010\n\
                00001000\n\
                00000001\n\
                01000000\n\
                00010000\n\
                00000100\n\
                001000000" );
           ]
          @ List.map
              (fun (fn, a, b, d) ->
                let a_str = Int64.to_string a in
                let b_str = Int64.to_string b in
                let d_str = Int64.to_string d in
                let expected = Int64.mul a b in
                let expected_str = Int64.to_string expected in
                ( fn,
                  String.concat " " [ a_str; b_str; d_str ],
                  String.concat "" [ expected_str; "0" ] ))
              [
                ("hw4programs/karatsuba.oat", 0L, 123456789L, 3L);
                ("hw4programs/karatsuba.oat", 987654321L, 0L, 3L);
                ("hw4programs/karatsuba.oat", 1L, 81985529216486895L, 3L);
                ("hw4programs/karatsuba.oat", -1L, 42L, 3L);
                ("hw4programs/karatsuba.oat", -1L, -1L, 3L);
                ("hw4programs/karatsuba.oat", 4294967296L, 4294967296L, 3L);
                ("hw4programs/karatsuba.oat", 4294967295L, 4294967295L, 3L);
                ("hw4programs/karatsuba.oat", -4294967296L, 3L, 3L);
                ("hw4programs/karatsuba.oat", 65536L, 65536L, 3L);
                ("hw4programs/karatsuba.oat", -9223372036854775808L, 2L, 3L);
              ]) );
  ]
