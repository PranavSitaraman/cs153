define i64 @sum8(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7) {
entry:
  %s0 = add i64 %a0, %a1
  %s1 = add i64 %a2, %a3
  %s2 = add i64 %a4, %a5
  %s3 = add i64 %a6, %a7
  %t0 = add i64 %s0, %s1
  %t1 = add i64 %s2, %s3
  %r  = add i64 %t0, %t1
  ret i64 %r
}

define i64 @sum6(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f) {
entry:
  %ab = add i64 %a, %b
  %cd = add i64 %c, %d
  %ef = add i64 %e, %f
  %t = add i64 %ab, %cd
  %r = add i64 %t, %ef
  ret i64 %r
}

define i64 @fac(i64 %n) {
entry:
  %is1 = icmp sle i64 %n, 1
  br i1 %is1, label %base, label %rec
base:
  ret i64 1
rec:
  %n1 = sub i64 %n, 1
  %r  = call i64 @fac(i64 %n1)
  %p  = mul i64 %r, %n
  ret i64 %p
}

declare i64 @is_odd(i64)
define i64 @is_even(i64 %n) {
entry:
  %z = icmp eq i64 %n, 0
  br i1 %z, label %yes, label %recur
yes:
  ret i64 1
recur:
  %m = sub i64 %n, 1
  %r = call i64 @is_odd(i64 %m)
  ret i64 %r
}

define i64 @is_odd(i64 %n) {
entry:
  %z = icmp eq i64 %n, 0
  br i1 %z, label %no, label %recur
no:
  ret i64 0
recur:
  %m = sub i64 %n, 1
  %r = call i64 @is_even(i64 %m)
  ret i64 %r
}

define i64 @seven() { entry: ret i64 7 }

@FN = global i64 0

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; sum8(10..17) = 108
  %r8 = call i64 @sum8(i64 10, i64 11, i64 12, i64 13, i64 14, i64 15, i64 16, i64 17)
  ; sum6(1..6) = 21
  %r6 = call i64 @sum6(i64 1, i64 2, i64 3, i64 4, i64 5, i64 6)
  ; fac(6) = 720
  %rf = call i64 @fac(i64 6)
  ; is_even(41) = 0
  %re = call i64 @is_even(i64 41)

  ; indirect call to @seven
  %addr = bitcast i64 ()* @seven to i64
  store i64 %addr, i64* @FN
  %loaded = load i64, i64* @FN
  %fp = bitcast i64 %loaded to i64 ()*
  %ri = call i64 %fp()

  %t0 = add i64 %r8, %r6       ; 108+21=129
  %t1 = add i64 %t0, %rf       ; 129+720=849
  %t2 = add i64 %t1, %re       ; 849+0=849
  %ans = add i64 %t2, %ri      ; 849+7=856
  ret i64 %ans
}
