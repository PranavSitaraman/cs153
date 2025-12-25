%point = type { i64, i64 }

define %point @f(i64 %0, i64 %1) {
  %3 = alloca %point
  %4 = getelementptr %point, %point* %3, i32 0, i32 0
  %5 = getelementptr %point, %point* %3, i32 0, i32 1
  store i64 %0, i64* %4
  store i64 %1, i64* %5
  %6 = load %point, %point* %3
  ret %point %6
}

define i64 @main(i64 %argc, i8** %arcv) {
  %1 = call %point @f(i64 5, i64 6)
  %2 = alloca %point
  store %point %1, %point* %2
  %3 = getelementptr %point, %point* %2, i32 0, i32 1
  %4 = load i64, i64* %3
  ret i64 %4
}