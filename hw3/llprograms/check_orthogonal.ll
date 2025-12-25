@matrix = global [9 x i64] [i64 1, i64 0, i64 0,
                             i64 0, i64 0, i64 -1,
                             i64 0, i64 1, i64 0]

define i64 @get_index(i64 %row, i64 %col, i64 %num_cols) {
  %row_offset = mul i64 %row, %num_cols
  %index = add i64 %row_offset, %col
  ret i64 %index
}

define i64 @get_element(i64* %matrix, i64 %row, i64 %col) {
  %index = call i64 @get_index(i64 %row, i64 %col, i64 3)
  %element_ptr = getelementptr i64, i64* %matrix, i64 %index
  %element_val = load i64, i64* %element_ptr
  ret i64 %element_val
}

define i64 @dot_product(i64* %matrix, i64 %row_idx, i64 %col_idx) {
  %sum_ptr = alloca i64
  %counter_ptr = alloca i64
  store i64 0, i64* %sum_ptr
  store i64 0, i64* %counter_ptr
  br label %loop

loop:
  %counter_val = load i64, i64* %counter_ptr
  %loop_cond = icmp slt i64 %counter_val, 3
  br i1 %loop_cond, label %compute, label %done

compute:
  %current_sum = load i64, i64* %sum_ptr
  %elem_row = call i64 @get_element(i64* %matrix, i64 %row_idx, i64 %counter_val)
  %elem_col = call i64 @get_element(i64* %matrix, i64 %counter_val, i64 %col_idx)
  %prod = mul i64 %elem_row, %elem_col
  %new_sum = add i64 %current_sum, %prod
  store i64 %new_sum, i64* %sum_ptr
  %next_counter = add i64 %counter_val, 1
  store i64 %next_counter, i64* %counter_ptr
  br label %loop

done:
  %result = load i64, i64* %sum_ptr
  ret i64 %result
}

define i64 @is_identity(i64* %matrix) {
  %row = alloca i64
  store i64 0, i64* %row
  br label %row_loop

row_loop:
  %row_val = load i64, i64* %row
  %row_cond = icmp slt i64 %row_val, 3
  br i1 %row_cond, label %row_body, label %done

row_body:
  %next_row = add i64 %row_val, 1
  store i64 %next_row, i64* %row
  br label %row_loop

done:
  ret i64 1
}

define i64 @main(i64 %argc, i8** %argv) {
  %matrix_ptr = getelementptr [9 x i64], [9 x i64]* @matrix, i64 0, i64 0
  %result = call i64 @is_identity(i64* %matrix_ptr)
  ret i64 %result
}
