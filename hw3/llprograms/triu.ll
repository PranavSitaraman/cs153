; define constant 3x3 matrix to be used as input for the test.
@test_matrix = global [9 x i64] [i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7, i64 8, i64 9]


define i64 @main(i64 %argc, i8** %argv) {
entry:
  %matrix_ptr = getelementptr [9 x i64], [9 x i64]* @test_matrix, i64 0, i64 0
  call i64* @triu(i64* %matrix_ptr, i64 3, i64 3)
  %result_ptr = getelementptr [9 x i64], [9 x i64]* @test_matrix, i64 0, i64 8
  %result_val = load i64, i64* %result_ptr
  ret i64 %result_val
}


; calculate index in a flattened row-major matrix
define i64 @get_index(i64 %row, i64 %col, i64 %num_cols) {
  %i_x_cols = mul i64 %row, %num_cols
  %index = add i64 %i_x_cols, %col
  ret i64 %index
}

; take in a flattened matrix and compute the upper triangular of the input matrix in place
define i64* @triu(i64* %matrix, i64 %rows, i64 %cols) {
    %i = alloca i64
    %j = alloca i64
    store i64 0, i64* %i ; initialize our i, j and begin the loop
    br label %outer_loop

outer_loop:
    %i_val = load i64, i64* %i
    %i_cond = icmp slt i64 %i_val, %rows ; make sure i < rows to continue looping
    br i1 %i_cond, label %inner_loop_init, label %end_outer

inner_loop_init:
    store i64 0, i64* %j ; initialize j to 0 at the start of an inner loop
    br label %inner_loop

inner_loop:
    %j_val = load i64, i64* %j
    %j_cond = icmp slt i64 %j_val, %cols ; check j with cols to see if we end inner loop
    br i1 %j_cond, label %compute, label %end_inner

compute:
    %i_val2 = load i64, i64* %i
    %j_val2 = load i64, i64* %j
    %cond = icmp slt i64 %j_val2, %i_val2
    br i1 %cond, label %store_zero, label %increment_j

store_zero:
    %index = call i64 @get_index(i64 %i_val2, i64 %j_val2, i64 %cols)
    %elem_ptr = getelementptr i64, i64* %matrix, i64 %index ; get pointer into the input matrix
    store i64 0, i64* %elem_ptr
    br label %increment_j

increment_j:
    %j_val3 = load i64, i64* %j
    %j_next = add i64 %j_val3, 1
    store i64 %j_next, i64* %j
    br label %inner_loop

end_inner:
    %i_val3 = load i64, i64* %i
    %i_next = add i64 %i_val3, 1
    store i64 %i_next, i64* %i
    br label %outer_loop

end_outer:
    ret i64* %matrix
}


