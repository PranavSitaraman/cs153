; argloc_alignment_stress.ll
; - f has 14 args (8 on stack)
; - f calls mix13 with 13 args (7 on stack → requires padding in caller)
; - many locals and several allocas
; returns a small checksum so exit code is < 256

define i64 @mix13(
  i64 %b0,  i64 %b1,  i64 %b2,  i64 %b3,  i64 %b4,  i64 %b5,  i64 %b6,
  i64 %b7,  i64 %b8,  i64 %b9,  i64 %b10, i64 %b11, i64 %b12
) {
entry:
  ; weighted sum: Σ (i+2) * b_i  for i=0..12
  %m0  = mul i64 %b0,  2
  %m1  = mul i64 %b1,  3
  %m2  = mul i64 %b2,  4
  %m3  = mul i64 %b3,  5
  %m4  = mul i64 %b4,  6
  %m5  = mul i64 %b5,  7
  %m6  = mul i64 %b6,  8
  %m7  = mul i64 %b7,  9
  %m8  = mul i64 %b8,  10
  %m9  = mul i64 %b9,  11
  %m10 = mul i64 %b10, 12
  %m11 = mul i64 %b11, 13
  %m12 = mul i64 %b12, 14

  %s0  = add i64 %m0, %m1
  %s1  = add i64 %s0, %m2
  %s2  = add i64 %s1, %m3
  %s3  = add i64 %s2, %m4
  %s4  = add i64 %s3, %m5
  %s5  = add i64 %s4, %m6
  %s6  = add i64 %s5, %m7
  %s7  = add i64 %s6, %m8
  %s8  = add i64 %s7, %m9
  %s9  = add i64 %s8, %m10
  %s10 = add i64 %s9, %m11
  %s11 = add i64 %s10, %m12

  ret i64 %s11
}

define i64 @f(
  i64 %a0,  i64 %a1,  i64 %a2,  i64 %a3,  i64 %a4,  i64 %a5,  i64 %a6,
  i64 %a7,  i64 %a8,  i64 %a9,  i64 %a10, i64 %a11, i64 %a12, i64 %a13
) {
entry:
  ; --- create many locals (ssa temps) to bloat the layout
  %t0 = add i64 %a0, 1
  %t1 = mul i64 %t0, 2
  %t2 = xor i64 %t1, 3
  %t3 = add i64 %t2, 4
  %t4 = mul i64 %t3, 5
  %t5 = xor i64 %t4, 6
  %t6 = add i64 %t5, 7
  %t7 = mul i64 %t6, 8
  %t8 = xor i64 %t7, 9
  %t9 = add i64 %t8, 10
  %t10 = mul i64 %t9, 11
  %t11 = xor i64 %t10, 12
  %t12 = add i64 %t11, 13
  %t13 = mul i64 %t12, 14
  %t14 = xor i64 %t13, 15
  %t15 = add i64 %t14, 16
  %t16 = mul i64 %t15, 17
  %t17 = xor i64 %t16, 18
  %t18 = add i64 %t17, 19
  %t19 = mul i64 %t18, 20

  ; --- a few allocas (each rounded to 16B by your backend)
  %p0 = alloca i64
  %p1 = alloca i64
  %p2 = alloca i64

  store i64 %t19, i64* %p0
  store i64 111,  i64* %p1
  store i64 222,  i64* %p2

  %ld0 = load i64, i64* %p0
  %ld1 = load i64, i64* %p1
  %ld2 = load i64, i64* %p2

  ; base weighted sum for 14 args: Σ (i+1) * a_i
  %w0  = mul i64 %a0, 1
  %w1  = mul i64 %a1, 2
  %w2  = mul i64 %a2, 3
  %w3  = mul i64 %a3, 4
  %w4  = mul i64 %a4, 5
  %w5  = mul i64 %a5, 6
  %w6  = mul i64 %a6, 7
  %w7  = mul i64 %a7, 8
  %w8  = mul i64 %a8, 9
  %w9  = mul i64 %a9, 10
  %w10 = mul i64 %a10, 11
  %w11 = mul i64 %a11, 12
  %w12 = mul i64 %a12, 13
  %w13 = mul i64 %a13, 14

  %sA0 = add i64 %w0, %w1
  %sA1 = add i64 %sA0, %w2
  %sA2 = add i64 %sA1, %w3
  %sA3 = add i64 %sA2, %w4
  %sA4 = add i64 %sA3, %w5
  %sA5 = add i64 %sA4, %w6
  %sA6 = add i64 %sA5, %w7
  %sA7 = add i64 %sA6, %w8
  %sA8 = add i64 %sA7, %w9
  %sA9 = add i64 %sA8, %w10
  %sA10 = add i64 %sA9, %w11
  %sA11 = add i64 %sA10, %w12
  %sA12 = add i64 %sA11, %w13

  ; --- call helper with 13 args (7 stack args → caller must pad)
  ; mix13 gets: 5,4,3,2,1,0,1,2,3,4,5,6,7
  %m = call i64 @mix13(
    i64 5, i64 4, i64 3, i64 2, i64 1, i64 0, i64 1,
    i64 2, i64 3, i64 4, i64 5, i64 6, i64 7
  )

  ; Combine: locals + loads + base sum + helper
  %c0 = add i64 %sA12, %m
  %c1 = add i64 %c0,   %ld0
  %c2 = add i64 %c1,   %ld1
  %c3 = add i64 %c2,   %ld2

  ; return low byte (exit code range). Use &255 = value & 0xff
  %mask = and i64 %c3, 255
  ret i64 %mask
}

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; call f with 14 args = 1..14 (a0..a13)
  %r = call i64 @f(
    i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7,
    i64 8, i64 9, i64 10, i64 11, i64 12, i64 13, i64 14
  )
  ret i64 %r
}
