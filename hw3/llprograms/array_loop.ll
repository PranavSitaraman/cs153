%cont = type { i64, [10 x i64], i64 }

@g = global %cont { i64 3, [10 x i64] [ i64 10, i64 9, i64 8, i64 7, i64 6, i64 5, i64 4, i64 3, i64 2, i64 1 ], i64 5 }

define i64 @scale(i64 %x, i64 %m) {
  %1 = mul i64 %x, %m
  ret i64 %1
}

define i64 @helper(%cont* %s, i64 %n) {
  %i = alloca i64
  %sum = alloca i64
  %accval = alloca i64
  store i64 0, i64* %i
  store i64 0, i64* %sum
  br label %loop
loop:
  %1 = load i64, i64* %i
  %2 = icmp slt i64 %1, %n
  br i1 %2, label %body, label %done
body:
  %3 = getelementptr %cont, %cont* %s, i32 0, i32 0
  %4 = load i64, i64* %3
  %5 = getelementptr %cont, %cont* %s, i32 0, i32 2
  %6 = load i64, i64* %5
  %7 = load i64, i64* %i
  %8 = getelementptr %cont, %cont* %s, i32 0, i32 1, i64 %7
  %9 = load i64, i64* %8
  %10 = and i64 %7, 1
  %11 = icmp eq i64 %10, 0
  br i1 %11, label %even, label %odd
even:
  %12 = call i64 @scale(i64 %9, i64 %4)
  store i64 %12, i64* %accval
  br label %accum
odd:
  %13 = call i64 @scale(i64 %9, i64 %6)
  store i64 %13, i64* %accval
  br label %accum
accum:
  %14 = load i64, i64* %accval
  %15 = load i64, i64* %sum
  %16 = add i64 %15, %14
  store i64 %16, i64* %sum
  %17 = load i64, i64* %i
  %18 = add i64 %17, 1
  store i64 %18, i64* %i
  br label %loop
done:
  %19 = load i64, i64* %sum
  ret i64 %19
}

define i64 @main() {
  %1 = call i64 @helper(%cont* @g, i64 10)
  ret i64 %1
}


