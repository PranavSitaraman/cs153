define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; sum 1..10 = 55
  %sum = alloca i64
  store i64 0, i64* %sum
  %i = alloca i64
  store i64 1, i64* %i
  br label %loop

loop:
  %iv = load i64, i64* %i
  %c  = icmp sle i64 %iv, 10
  br i1 %c, label %body, label %done

body:
  %sv = load i64, i64* %sum
  %ns = add i64 %sv, %iv
  store i64 %ns, i64* %sum
  %ni = add i64 %iv, 1
  store i64 %ni, i64* %i
  br label %loop

done:
  %s0 = load i64, i64* %sum    ; 55
  ; aliasing pointer
  %p  = alloca i64
  %q  = bitcast i64* %p to i64*
  store i64 %s0, i64* %p
  %s1 = load i64, i64* %q      ; 55
  %k  = add i64 %s1, 1000      ; 1055

  ; more stack work: *2 + 5
  %t  = alloca i64
  store i64 %k, i64* %t
  %tv = load i64, i64* %t
  %x  = mul i64 %tv, 2         ; 2110
  %r  = add i64 %x, 5          ; 2115
  ret i64 %r
}
