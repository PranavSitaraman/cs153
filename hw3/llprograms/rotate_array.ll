@input = global [10 x i64] [ i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7, i64 8, i64 9 ]
@output = global [10 x i64] [ i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0 ]

define i64 @main(i64 %argc, i8** %argv) {
  %src = getelementptr [10 x i64], [10 x i64]* @input, i32 0, i32 0
  %dst = getelementptr [10 x i64], [10 x i64]* @output, i32 0, i32 0
  call void @rotate_left(i64* %src, i64* %dst, i64 10, i64 3)
  %first = getelementptr [10 x i64], [10 x i64]* @output, i32 0, i32 0
  %value = load i64, i64* %first
  ret i64 %value
}

define void @rotate_left(i64* %src, i64* %dst, i64 %size, i64 %k) {
  %norm = alloca i64
  %i = alloca i64
  %idx = alloca i64
  store i64 %k, i64* %norm
  br label %reduce

reduce:
  %norm_val = load i64, i64* %norm
  %needs_reduce = icmp sge i64 %norm_val, %size
  br i1 %needs_reduce, label %reduce_step, label %reduce_done

reduce_step:
  %norm_curr = load i64, i64* %norm
  %norm_next = sub i64 %norm_curr, %size
  store i64 %norm_next, i64* %norm
  br label %reduce

reduce_done:
  store i64 0, i64* %i
  br label %copy_loop

copy_loop:
  %i_val = load i64, i64* %i
  %loop_cmp = icmp slt i64 %i_val, %size
  br i1 %loop_cmp, label %copy_body, label %copy_end

copy_body:
  %norm_base = load i64, i64* %norm
  %sum = add i64 %i_val, %norm_base
  store i64 %sum, i64* %idx
  br label %wrap_check

wrap_check:
  %idx_val = load i64, i64* %idx
  %wrap_needed = icmp sge i64 %idx_val, %size
  br i1 %wrap_needed, label %wrap_step, label %wrap_done

wrap_step:
  %idx_curr = load i64, i64* %idx
  %idx_next = sub i64 %idx_curr, %size
  store i64 %idx_next, i64* %idx
  br label %wrap_check

wrap_done:
  %final_idx = load i64, i64* %idx
  %src_ptr = getelementptr i64, i64* %src, i64 %final_idx
  %elt = load i64, i64* %src_ptr
  %dst_ptr = getelementptr i64, i64* %dst, i64 %i_val
  store i64 %elt, i64* %dst_ptr
  %next_i = add i64 %i_val, 1
  store i64 %next_i, i64* %i
  br label %copy_loop

copy_end:
  ret void
}