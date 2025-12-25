@X = global i64 777
@B = global [3 x i64] [ i64 8, i64 9, i64 10 ]
@G = global i64 1

define void @bump() {
entry:
  %v = load i64, i64* @G
  %n = add i64 %v, 1
  store i64 %n, i64* @G
  ret void
}

define i64 @main(i64 %argc, i8** %argv) {
entry:
  call void @bump()
  call void @bump()            ; G becomes 3

  ; read X via bitcast i64* -> i8* -> i64*
  %p8  = bitcast i64* @X to i8*
  %p64 = bitcast i8* %p8 to i64*
  %vx  = load i64, i64* %p64   ; 777

  ; pick B[2] = 10
  %base = getelementptr [3 x i64], [3 x i64]* @B, i64 0, i64 0
  %p    = getelementptr i64, i64* %base, i64 2
  %vb   = load i64, i64* %p    ; 10

  %vg = load i64, i64* @G      ; 3
  %t0 = add i64 %vx, %vb       ; 787
  %r  = add i64 %t0, %vg       ; 790
  ret i64 %r
}
