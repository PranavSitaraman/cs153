define i64 @fib(i64 %n) {
entry:
  %lt2 = icmp slt i64 %n, 2
  br i1 %lt2, label %base, label %rec
base:
  ret i64 %n
rec:
  %n1 = sub i64 %n, 1
  %n2 = sub i64 %n, 2
  %f1 = call i64 @fib(i64 %n1)
  %f2 = call i64 @fib(i64 %n2)
  %r = add i64 %f1, %f2
  ret i64 %r
}

@ARR = global [5 x i64] [ i64 1, i64 2, i64 3, i64 4, i64 5 ]

define i64 @sum6(i64 %a, i64 %b, i64 %c, i64 %d, i64 %e, i64 %f) {
entry:
  %ab = add i64 %a, %b
  %cd = add i64 %c, %d
  %ef = add i64 %e, %f
  %t = add i64 %ab, %cd
  %r = add i64 %t, %ef
  ret i64 %r
}

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; fib(10) = 55
  %F = call i64 @fib(i64 10)

  ; sum of ARR = 15
  %base = getelementptr [5 x i64], [5 x i64]* @ARR, i64 0, i64 0
  %i = alloca i64
  %s = alloca i64
  store i64 0, i64* %i
  store i64 0, i64* %s
  br label %L
L:
  %iv = load i64, i64* %i
  %c = icmp slt i64 %iv, 5
  br i1 %c, label %B, label %D
B:
  %p = getelementptr i64, i64* %base, i64 %iv
  %v = load i64, i64* %p
  %sv = load i64, i64* %s
  %ns = add i64 %sv, %v
  store i64 %ns, i64* %s
  %ni = add i64 %iv, 1
  store i64 %ni, i64* %i
  br label %L
D:
  %S = load i64, i64* %s

  ; sum6(1..6) = 21
  %K = call i64 @sum6(i64 1, i64 2, i64 3, i64 4, i64 5, i64 6)

  %t0 = add i64 %F, %S     ; 55+15=70
  %r  = add i64 %t0, %K    ; 70+21=91
  ret i64 %r
}
