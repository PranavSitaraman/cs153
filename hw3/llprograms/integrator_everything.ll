; touch a global via bitcast & store/load, a function call, some shifts & masks

@H = global i64 0

define i64 @noop(i64 %x) { entry: ret i64 %x }

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; store 12 into H via bitcast
  %p8  = bitcast i64* @H to i8*
  %p64 = bitcast i8* %p8 to i64*
  store i64 12, i64* %p64
  %h   = load i64, i64* @H       ; 12

  ; compute (0xffffffff * 3) + (5*7) + h
  %m = mul i64 4294967295, 3     ; = 12,884,901,885
  %c = mul i64 5, 7              ; = 35
  %t = add i64 %m, %c            ; 12,884,901,920
  %r = add i64 %t, %h            ; 12,884,901,932

  ; run through a call that returns its arg (exercises call/ret path)
  %ret = call i64 @noop(i64 %r)
  ret i64 %ret
}
