open Util.Assert
open Hellocaml

(* These tests are provided by you -- they will be graded manually *)

(* You should also add additional test cases here to help you   *)
(* debug your program.                                          *)

let ctxt3 : ctxt = [ ("x", 2L); ("y", 7L); ("z", -3L) ]

let student_tests : suite =
  (* Test expressions *)
  let e1 =
    Add
      ( Add (Mult (Const 2L, Var "x"), Mult (Const 3L, Var "x")),
        Add (Neg (Neg (Var "x")), Mult (Const (-1L), Var "x")) )
  in
  let e2 =
    Add
      ( Mult (Const 1L, Mult (Const 7L, Const 6L)),
        Add
          ( Add (Const 10L, Mult (Const 0L, Var "z")),
            Neg (Add (Const 2L, Const 6L)) ) )
  in
  let e3 =
    Mult (Mult (Neg (Add (Neg (Var "x"), Const 3L)), Const (-1L)), Const (-1L))
  in
  let e4 =
    Add (Add (Mult (Const 4L, Var "y"), Var "y"), Mult (Const (-3L), Var "y"))
  in
  let e5 =
    Mult
      (Add (Neg (Neg (Var "p")), Const 0L), Mult (Const 1L, Neg (Neg (Var "q"))))
  in
  let e6 =
    Add
      ( Mult (Add (Const 0L, Var "x"), Add (Const 1L, Var "y")),
        Add (Mult (Const 0L, Var "z"), Mult (Var "w", Const 1L)) )
  in
  let e7 =
    Add
      ( Mult (Neg (Var "x"), Neg (Var "y")),
        Neg (Mult (Const (-2L), Mult (Var "x", Var "y"))) )
  in
  let e8 =
    Add
      ( Add
          ( Mult (Add (Const 2L, Const 3L), Add (Const 4L, Const (-4L))),
            Neg (Neg (Var "x")) ),
        Mult (Const 0L, Add (Var "x", Const 100L)) )
  in
  let e9 = Add (Neg (Add (Var "x", Neg (Var "y"))), Var "z") in
  let e10 =
    Add
      ( Mult (Const 2L, Mult (Var "x", Var "y")),
        Mult (Const 3L, Mult (Var "x", Var "y")) )
  in

  (* Optimized forms *)
  let o1 = Mult (Const 5L, Var "x") in
  let o2 = Const 44L in
  let o3 = Add (Var "x", Const (-3L)) in
  let o4 = Mult (Const 2L, Var "y") in
  let o5 = Mult (Var "p", Var "q") in
  let o6 = Add (Mult (Var "x", Add (Var "y", Const 1L)), Var "w") in
  let o7 = Mult (Const 3L, Mult (Var "x", Var "y")) in
  let o8 = Var "x" in
  let o9 = Add (Neg (Add (Var "x", Neg (Var "y"))), Var "z") in
  let o10 = Mult (Const 5L, Mult (Var "x", Var "y")) in

  [
    Test
      ( "Student-Provided Tests For Problem 1-3",
        [
          ("case1", assert_eqf (fun () -> 42) prob3_ans);
          ("case2", assert_eqf (fun () -> 25) (prob3_case2 17));
          ("case3", assert_eqf (fun () -> prob3_case3) 64);
        ] );
    Test
      ( "Student-Provided Tests For Problem 4-3",
        [
          ("case1", assert_eqf (fun () -> interpret ctxt3 e1) 10L);
          ("case2", assert_eqf (fun () -> interpret ctxt3 e2) 44L);
          ("case3", assert_eqf (fun () -> interpret ctxt3 e3) (-1L));
          ("case4", assert_eqf (fun () -> interpret ctxt3 e4) 14L);
          (* Not_found expected due to missing p/q in ctxt3 *)
          ( "case5",
            fun () ->
              try
                ignore (interpret ctxt3 e5);
                failwith "bad interpret"
              with Not_found -> () );
          (* Not_found expected due to missing w in ctxt3 *)
          ( "case6",
            fun () ->
              try
                ignore (interpret ctxt3 e6);
                failwith "bad interpret"
              with Not_found -> () );
          ("case7", assert_eqf (fun () -> interpret ctxt3 e7) 42L);
          ("case8", assert_eqf (fun () -> interpret ctxt3 e8) 2L);
          ("case-9", assert_eqf (fun () -> interpret ctxt3 e9) 2L);
          ("case-10", assert_eqf (fun () -> interpret ctxt3 e10) 70L);
        ] );
    Test
      ( "Student-Provided Tests For Problem 4-4",
        [
          ("case1", assert_eqf (fun () -> optimize e1) o1);
          ("case2", assert_eqf (fun () -> optimize e2) o2);
          ("case3", assert_eqf (fun () -> optimize e3) o3);
          ("case4", assert_eqf (fun () -> optimize e4) o4);
          ("case5", assert_eqf (fun () -> optimize e5) o5);
          ("case6", assert_eqf (fun () -> optimize e6) o6);
          ("case7", assert_eqf (fun () -> optimize e7) o7);
          ("case8", assert_eqf (fun () -> optimize e8) o8);
          ("case-9", assert_eqf (fun () -> optimize e9) o9);
          ("case-10", assert_eqf (fun () -> optimize e10) o10);
        ] );
    Test
      ( "Student-Provided Tests For Problem 5",
        [
          ( "case1",
            assert_eqf (fun () -> run ctxt3 (compile e1)) (interpret ctxt3 e1)
          );
          ( "case2",
            assert_eqf (fun () -> run ctxt3 (compile e2)) (interpret ctxt3 e2)
          );
          ( "case3",
            assert_eqf (fun () -> run ctxt3 (compile e3)) (interpret ctxt3 e3)
          );
          ( "case4",
            assert_eqf (fun () -> run ctxt3 (compile e4)) (interpret ctxt3 e4)
          );
          (* Not_found expected, check generated 'stack' instructions instead *)
          ( "case5",
            assert_eqf
              (fun () -> compile e5)
              [
                IPushV "p";
                INeg;
                INeg;
                IPushC 0L;
                IAdd;
                IPushC 1L;
                IPushV "q";
                INeg;
                INeg;
                IMul;
                IMul;
              ] );
          (* Not_found expected, check generated 'stack' instructions instead *)
          ( "case6",
            assert_eqf
              (fun () -> compile e6)
              [
                IPushC 0L;
                IPushV "x";
                IAdd;
                IPushC 1L;
                IPushV "y";
                IAdd;
                IMul;
                IPushC 0L;
                IPushV "z";
                IMul;
                IPushV "w";
                IPushC 1L;
                IMul;
                IAdd;
                IAdd;
              ] );
          ( "case7",
            assert_eqf (fun () -> run ctxt3 (compile e7)) (interpret ctxt3 e7)
          );
          ( "case8",
            assert_eqf (fun () -> run ctxt3 (compile e8)) (interpret ctxt3 e8)
          );
          ( "case-9",
            assert_eqf (fun () -> run ctxt3 (compile e9)) (interpret ctxt3 e9)
          );
          ( "case-10",
            assert_eqf (fun () -> run ctxt3 (compile e10)) (interpret ctxt3 e10)
          );
        ] );
  ]
