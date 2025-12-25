; Globals to pluck from:
@N = global [2 x { i64, [3 x i64] }] [
  { i64, [3 x i64] } { i64 11, [3 x i64] [ i64 1, i64 2, i64 3 ] },
  { i64, [3 x i64] } { i64 22, [3 x i64] [ i64 7, i64 99, i64 5 ] }
]
@A = global [5 x i64] [ i64 10, i64 20, i64 30, i64 40, i64 50 ]
@S = global { i64, i64, i64 } { i64 3, i64 5, i64 7 }

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; N[1].field1[1] = 99
  %p0 = getelementptr [2 x { i64, [3 x i64] }], [2 x { i64, [3 x i64] }]* @N, i64 0, i64 1
  %p1 = getelementptr { i64, [3 x i64] }, { i64, [3 x i64] }* %p0, i32 0, i32 1
  %p2 = getelementptr [3 x i64], [3 x i64]* %p1, i64 0, i64 1
  %vN = load i64, i64* %p2

  ; A[3] = 40
  %abase = getelementptr [5 x i64], [5 x i64]* @A, i64 0, i64 0
  %pA = getelementptr i64, i64* %abase, i64 3
  %vA = load i64, i64* %pA

  ; S.{1} = 5
  %pS = getelementptr { i64, i64, i64 }, { i64, i64, i64 }* @S, i64 0, i32 1
  %vS = load i64, i64* %pS

  %t = add i64 %vN, %vA    ; 99+40=139
  %r = add i64 %t, %vS     ; 139+5=144
  ret i64 %r
}
