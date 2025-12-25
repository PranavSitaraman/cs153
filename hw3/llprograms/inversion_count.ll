@arr = global [20 x i64] [
    i64 12, i64 3, i64 15, i64 6, i64 11,
    i64 2, i64 18, i64 4, i64 14, i64 13,
    i64 20, i64 16, i64 8, i64 1, i64 17,
    i64 19, i64 9, i64 10, i64 7, i64 5
]

define i64 @count_inversions([20 x i64]* %arr_ptr, i64 %n) {
  %inv = alloca i64
  store i64 0, i64* %inv

  %i = alloca i64
  store i64 0, i64* %i
  br label %loop_i

loop_i:
  %i_val = load i64, i64* %i
  %i_cmp = icmp slt i64 %i_val, %n
  br i1 %i_cmp, label %loop_j_init, label %done

loop_j_init:
  %j = alloca i64
  %i_val_j = load i64, i64* %i
  %j_start = add i64 %i_val_j, 1
  store i64 %j_start, i64* %j
  br label %loop_j

loop_j:
  %j_val = load i64, i64* %j
  %j_cmp = icmp slt i64 %j_val, %n
  br i1 %j_cmp, label %compare, label %inc_i

compare:
  %i_idx = load i64, i64* %i
  %elem_i_ptr = getelementptr [20 x i64], [20 x i64]* %arr_ptr, i64 0, i64 %i_idx
  %elem_i = load i64, i64* %elem_i_ptr

  %j_idx = load i64, i64* %j
  %elem_j_ptr = getelementptr [20 x i64], [20 x i64]* %arr_ptr, i64 0, i64 %j_idx
  %elem_j = load i64, i64* %elem_j_ptr

  %cmp = icmp sgt i64 %elem_i, %elem_j
  br i1 %cmp, label %inc_inv, label %no_inc

inc_inv:
  %inv_val = load i64, i64* %inv
  %inv_next = add i64 %inv_val, 1
  store i64 %inv_next, i64* %inv
  br label %no_inc

no_inc:
  %j_val2 = load i64, i64* %j
  %j_next = add i64 %j_val2, 1
  store i64 %j_next, i64* %j
  br label %loop_j

inc_i:
  %i_val2 = load i64, i64* %i
  %i_next = add i64 %i_val2, 1
  store i64 %i_next, i64* %i
  br label %loop_i

done:
  %final = load i64, i64* %inv
  ret i64 %final
}

define i64 @main(i64 %argc, i8** %argv) {
  %inv = call i64 @count_inversions([20 x i64]* @arr, i64 20)
  ret i64 %inv
}
