define i64 @main(i64 %argc, i8** %argv) {
entry:
  %hi = shl i64 1, 63
  %wr = shl i64 %hi, 1                 ; wrap to 0
  %log = lshr i64 -1, 1                ; 0x7fff...fff
  %r = xor i64 %log, %wr               ; == %log
  ret i64 %r
}
