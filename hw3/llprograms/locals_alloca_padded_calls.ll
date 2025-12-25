; locals_alloca_padded_calls.ll
; deep builds large frames, many allocas, then issues calls with odd/even
; numbers of stack args. final checksum kept < 256.

define i64 @callee9(
  i64 %x0, i64 %x1, i64 %x2, i64 %x3, i64 %x4, i64 %x5, i64 %x6, i64 %x7, i64 %x8
) {
entry:
  ; Σ (i+1) * x_i
  %m0 = mul i64 %x0, 1
  %m1 = mul i64 %x1, 2
  %m2 = mul i64 %x2, 3
  %m3 = mul i64 %x3, 4
  %m4 = mul i64 %x4, 5
  %m5 = mul i64 %x5, 6
  %m6 = mul i64 %x6, 7
  %m7 = mul i64 %x7, 8
  %m8 = mul i64 %x8, 9

  %s0 = add i64 %m0, %m1
  %s1 = add i64 %s0, %m2
  %s2 = add i64 %s1, %m3
  %s3 = add i64 %s2, %m4
  %s4 = add i64 %s3, %m5
  %s5 = add i64 %s4, %m6
  %s6 = add i64 %s5, %m7
  %s7 = add i64 %s6, %m8
  ret i64 %s7
}

define i64 @callee12(
  i64 %y0, i64 %y1, i64 %y2, i64 %y3, i64 %y4, i64 %y5,
  i64 %y6, i64 %y7, i64 %y8, i64 %y9, i64 %y10, i64 %y11
) {
entry:
  ; Σ (i+1) * y_i
  %n0  = mul i64 %y0, 1
  %n1  = mul i64 %y1, 2
  %n2  = mul i64 %y2, 3
  %n3  = mul i64 %y3, 4
  %n4  = mul i64 %y4, 5
  %n5  = mul i64 %y5, 6
  %n6  = mul i64 %y6, 7
  %n7  = mul i64 %y7, 8
  %n8  = mul i64 %y8, 9
  %n9  = mul i64 %y9, 10
  %n10 = mul i64 %y10, 11
  %n11 = mul i64 %y11, 12

  %t0  = add i64 %n0, %n1
  %t1  = add i64 %t0, %n2
  %t2  = add i64 %t1, %n3
  %t3  = add i64 %t2, %n4
  %t4  = add i64 %t3, %n5
  %t5  = add i64 %t4, %n6
  %t6  = add i64 %t5, %n7
  %t7  = add i64 %t6, %n8
  %t8  = add i64 %t7, %n9
  %t9  = add i64 %t8, %n10
  %t10 = add i64 %t9, %n11
  ret i64 %t10
}

define i64 @deep(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5) {
entry:
  ; --- lots of locals (ssa temps)
  %u0  = add i64 %a0, 3
  %u1  = add i64 %u0,  4
  %u2  = sub i64 %u1,  2
  %u3  = xor i64 %u2,  7
  %u4  = mul i64 %u3,  5
  %u5  = add i64 %u4,  6
  %u6  = xor i64 %u5,  9
  %u7  = mul i64 %u6,  3
  %u8  = add i64 %u7,  11
  %u9  = sub i64 %u8,  8
  %u10 = xor i64 %u9,  13
  %u11 = mul i64 %u10, 2
  %u12 = add i64 %u11, 17
  %u13 = xor i64 %u12, 19
  %u14 = add i64 %u13, 23
  %u15 = mul i64 %u14, 7
  %u16 = xor i64 %u15, 29
  %u17 = add i64 %u16, 31
  %u18 = sub i64 %u17, 37
  %u19 = xor i64 %u18, 41
  %u20 = add i64 %u19, 43
  %u21 = mul i64 %u20, 5
  %u22 = xor i64 %u21, 47
  %u23 = add i64 %u22, 53
  %u24 = mul i64 %u23, 2
  %u25 = add i64 %u24, 59
  %u26 = sub i64 %u25, 61
  %u27 = xor i64 %u26, 67
  %u28 = add i64 %u27, 71
  %u29 = mul i64 %u28, 3
  %u30 = add i64 %u29, 73
  %u31 = sub i64 %u30, 79
  %u32 = xor i64 %u31, 83
  %u33 = add i64 %u32, 89
  %u34 = mul i64 %u33, 2
  %u35 = add i64 %u34, 97
  %u36 = sub i64 %u35, 101
  %u37 = add i64 %u36, 103

  ; --- many allocas (25)
  %p0 = alloca i64  ; we just store/load to exercise stack traffic
  %p1 = alloca i64
  %p2 = alloca i64
  %p3 = alloca i64
  %p4 = alloca i64
  %p5 = alloca i64
  %p6 = alloca i64
  %p7 = alloca i64
  %p8 = alloca i64
  %p9 = alloca i64
  %p10 = alloca i64
  %p11 = alloca i64
  %p12 = alloca i64
  %p13 = alloca i64
  %p14 = alloca i64
  %p15 = alloca i64
  %p16 = alloca i64
  %p17 = alloca i64
  %p18 = alloca i64
  %p19 = alloca i64
  %p20 = alloca i64
  %p21 = alloca i64
  %p22 = alloca i64
  %p23 = alloca i64
  %p24 = alloca i64

  store i64 %u37, i64* %p0
  store i64 111,  i64* %p1
  store i64 222,  i64* %p2
  store i64 333,  i64* %p3
  store i64 444,  i64* %p4
  store i64 555,  i64* %p5
  store i64 666,  i64* %p6
  store i64 777,  i64* %p7
  store i64 888,  i64* %p8
  store i64 999,  i64* %p9

  %l0 = load i64, i64* %p0
  %l1 = load i64, i64* %p1
  %l2 = load i64, i64* %p2

  ; --- call callee9 with 9 args (3 stack args → odd → padding)
  ; args9 = [a0,a1,a2,a3,a4,a5,7,8,9]
  %s9 = call i64 @callee9(
    i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 7, i64 8, i64 9
  )

  ; --- call callee12 with 12 args (6 stack args → even)
  ; args12 = [a5,a4,a3,a2,a1,a0,10,11,12,13,14,15]
  %s12 = call i64 @callee12(
    i64 %a5, i64 %a4, i64 %a3, i64 %a2, i64 %a1, i64 %a0,
    i64 10, i64 11, i64 12, i64 13, i64 14, i64 15
  )

  ; combine everything and return low byte
  %c0 = add i64 %s9,  %s12
  %c1 = add i64 %c0,  %l0
  %c2 = add i64 %c1,  %l1
  %c3 = add i64 %c2,  %l2
  %out = and i64 %c3, 255
  ret i64 %out
}

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; call deep with 6 args = 3..8
  %r = call i64 @deep(i64 3, i64 4, i64 5, i64 6, i64 7, i64 8)
  ret i64 %r
}
