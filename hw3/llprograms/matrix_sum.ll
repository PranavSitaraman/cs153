%row = type [3 x i64]

@matrix = global [2 x %row] [
  %row [ i64 10, i64 20, i64 30 ],
  %row [ i64 40, i64 50, i64 60 ]
]

; sum_row: Calculate the sum of all elements in a row
define i64 @sum_row(%row* %r) {
  %elem0_ptr = getelementptr %row, %row* %r, i32 0, i32 0
  %elem0 = load i64, i64* %elem0_ptr
  %elem1_ptr = getelementptr %row, %row* %r, i32 0, i32 1
  %elem1 = load i64, i64* %elem1_ptr
  %elem2_ptr = getelementptr %row, %row* %r, i32 0, i32 2
  %elem2 = load i64, i64* %elem2_ptr
  %sum1 = add i64 %elem0, %elem1
  %sum2 = add i64 %sum1, %elem2
  ret i64 %sum2
}

; is_large: Returns 1 if value > 100, otherwise 0
define i64 @is_large(i64 %val) {
  %cmp = icmp sgt i64 %val, 100
  br i1 %cmp, label %large, label %small
large:
  ret i64 1
small:
  ret i64 0
}

define i64 @main(i64 %argc, i8** %argv) {
  %row0_ptr = getelementptr [2 x %row], [2 x %row]* @matrix, i32 0, i32 0
  %row0_sum = call i64 @sum_row(%row* %row0_ptr)
  %row1_ptr = getelementptr [2 x %row], [2 x %row]* @matrix, i32 0, i32 1
  %row1_sum = call i64 @sum_row(%row* %row1_ptr)
  %total = add i64 %row0_sum, %row1_sum
  %is_large_result = call i64 @is_large(i64 %total)
  %cmp = icmp eq i64 %is_large_result, 1
  br i1 %cmp, label %apply_bonus, label %no_bonus
apply_bonus:
  %result_with_bonus = add i64 %total, 10
  ret i64 %result_with_bonus
no_bonus:
  ret i64 %total
}

