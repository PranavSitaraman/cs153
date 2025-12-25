define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; a = ((1<<60) >>>55) | ((-1 >>>1) & 0xFF)  = 31 | 255 = 255
  %x  = shl i64 1, 60
  %x2 = lshr i64 %x, 55
  %y  = lshr i64 -1, 1
  %y1 = and i64 %y, 255
  %a  = or i64 %x2, %y1

  ; b = ((-8 >>a 1) >>a 2) = -1  ; then b & 0xFF = 255
  %b0 = ashr i64 -8, 1
  %b1 = ashr i64 %b0, 2

  ; build a bitmask from comparisons:
  ; eq(7,7)=1<<8 (256), ne(5,6)=1<<5 (32), sgt(-1,-2)=1<<3 (8), sge(3,3)=1<<7 (128)
  %eq = icmp eq i64 7, 7
  %ne = icmp ne i64 5, 6
  %gt = icmp sgt i64 -1, -2
  %ge = icmp sge i64 3, 3

  %m0 = shl i64 %eq, 8
  %m1 = shl i64 %ne, 5
  %m2 = shl i64 %gt, 3
  %m3 = shl i64 %ge, 7
  %t01 = or i64 %m0, %m1
  %t23 = or i64 %m2, %m3
  %mask = or i64 %t01, %t23        ; 256+32+8+128 = 424

  %bmask = and i64 %b1, 255        ; -1 & 255 = 255
  %s = add i64 %a, %bmask          ; 255 + 255 = 510
  %r = add i64 %s, %mask           ; 510 + 424 = 934
  ret i64 %r
}
