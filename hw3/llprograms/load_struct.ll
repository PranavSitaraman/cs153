%point = type { i64, i64 }

@p1 = global %point { i64 4, i64 3 }

define i64 @main(i64 %argc, i8** %arcv) {
  %1 = load %point, %point* @p1
  %2 = alloca %point
  store %point %1, %point* %2
  %3 = getelementptr %point, %point* %2, i32 0, i32 1
  %4 = load i64, i64* %3
  ret i64 %4
}