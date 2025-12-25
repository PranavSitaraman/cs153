%Point = type { i64, i64 }

@points = global [5 x %Point] [ %Point { i64 1, i64 2 }, %Point { i64 -3, i64 4 }, %Point { i64 5, i64 -6 }, %Point { i64 7, i64 8 }, %Point { i64 -1, i64 10 } ]

define i64 @manhattan(%Point* %p) {
entry:
  %xptr = getelementptr %Point, %Point* %p, i32 0, i32 0
  %yptr = getelementptr %Point, %Point* %p, i32 0, i32 1
  %x = load i64, i64* %xptr
  %y = load i64, i64* %yptr
  %ax = alloca i64
  %ay = alloca i64
  %xneg = icmp slt i64 %x, 0
  br i1 %xneg, label %xneg_block, label %xpos_block
xneg_block:
  %nx = sub i64 0, %x
  store i64 %nx, i64* %ax
  br label %xend
xpos_block:
  store i64 %x, i64* %ax
  br label %xend
xend:
  %yneg = icmp slt i64 %y, 0
  br i1 %yneg, label %yneg_block, label %ypos_block
yneg_block:
  %ny = sub i64 0, %y
  store i64 %ny, i64* %ay
  br label %yend
ypos_block:
  store i64 %y, i64* %ay
  br label %yend
yend:
  %axv = load i64, i64* %ax
  %ayv = load i64, i64* %ay
  %sum = add i64 %axv, %ayv
  ret i64 %sum
}

define i64 @main(i64 %argc, i8** %argv) {
entry:
  %sum = alloca i64
  store i64 0, i64* %sum
  %i = alloca i64
  store i64 0, i64* %i
  br label %cond
cond:
  %iv = load i64, i64* %i
  %c = icmp slt i64 %iv, 5
  br i1 %c, label %body, label %end
body:
  %ptr = getelementptr [5 x %Point], [5 x %Point]* @points, i32 0, i64 %iv
  %m = call i64 @manhattan(%Point* %ptr)
  %s = load i64, i64* %sum
  %ns = add i64 %s, %m
  store i64 %ns, i64* %sum
  %inext = add i64 %iv, 1
  store i64 %inext, i64* %i
  br label %cond
end:
  %res = load i64, i64* %sum
  ret i64 %res
}


