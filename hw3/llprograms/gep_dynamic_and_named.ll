%Pair = type { i64, i64 }
@P = global %Pair { i64 7, i64 14 }
@W = global [4 x i64] [ i64 5, i64 15, i64 25, i64 35 ]

define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; choose index: if 2<3 then 3 else 0  (true -> 3)
  %c = icmp slt i64 2, 3
  br i1 %c, label %pick3, label %pick0
pick3:
  %idx = alloca i64
  store i64 3, i64* %idx
  br label %cont
pick0:
  %idx2 = alloca i64
  store i64 0, i64* %idx2
  br label %cont
cont:
  ; read the chosen idx
  %phi = alloca i64
  ; write either 3 or 0 into %phi based on which path we took
  ; (no PHI nodes in this subset; use stores)
  %is = icmp eq i1 %c, 1
  br i1 %is, label %w3, label %w0
w3:
  store i64 3, i64* %phi
  br label %afterw
w0:
  store i64 0, i64* %phi
  br label %afterw
afterw:
  %iv = load i64, i64* %phi

  ; W[iv]
  %base = getelementptr [4 x i64], [4 x i64]* @W, i64 0, i64 0
  %wp = getelementptr i64, i64* %base, i64 %iv
  %wv = load i64, i64* %wp        ; if iv=3 -> 35

  ; P.{1}=14 and P.{0}=7
  %p1 = getelementptr %Pair, %Pair* @P, i64 0, i32 1
  %v1 = load i64, i64* %p1
  %p0 = getelementptr %Pair, %Pair* @P, i64 0, i32 0
  %v0 = load i64, i64* %p0

  %tmp = add i64 %v1, %wv      ; 14 + 35 = 49
  %r   = add i64 %tmp, %v0     ; 49 + 7  = 56
  ret i64 %r
}
