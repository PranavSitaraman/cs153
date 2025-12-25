%ArrayStruct = type { i64, [5 x i64] }

define i64 @is_even(i64 %n) {
  %1 = and i64 %n, 1
  %2 = icmp eq i64 %1, 0
  %3 = select i1 %2, i64 1, i64 0
  ret i64 %3
}

define i64 @sum_even_elements(%ArrayStruct* %arr_ptr) {
entry:
  br label %loop_header

loop_header:
  %i = phi i64 [ 0, %entry ], [ %next_i, %loop_body ]
  %sum = phi i64 [ 0, %entry ], [ %new_sum, %loop_body ]
  %size_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr_ptr, i64 0, i32 0
  %size = load i64, i64* %size_ptr
  %cond = icmp slt i64 %i, %size
  br i1 %cond, label %loop_body, label %loop_exit

loop_body:
  %elem_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr_ptr, i64 0, i32 1, i64 %i
  %elem = load i64, i64* %elem_ptr
  %is_even_result = call i64 @is_even(i64 %elem)
  %cmp_even = icmp eq i64 %is_even_result, 1
  br i1 %cmp_even, label %add_elem, label %skip_elem

add_elem:
  %new_sum = add i64 %sum, %elem
  %next_i = add i64 %i, 1
  br label %loop_header

skip_elem:
  %next_i2 = add i64 %i, 1
  br label %loop_header

loop_exit:
  ret i64 %sum
}

define i64 @main(i64 %argc, i8** %argv) {
  %arr = alloca %ArrayStruct
  
  ; Initialize size field
  %size_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 0
  store i64 5, i64* %size_ptr
  
  ; Initialize array elements: [2, 5, 8, 3, 10]
  %elem0_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 1, i64 0
  store i64 2, i64* %elem0_ptr
  
  %elem1_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 1, i64 1
  store i64 5, i64* %elem1_ptr
  
  %elem2_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 1, i64 2
  store i64 8, i64* %elem2_ptr
  
  %elem3_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 1, i64 3
  store i64 3, i64* %elem3_ptr
  
  %elem4_ptr = getelementptr %ArrayStruct, %ArrayStruct* %arr, i64 0, i32 1, i64 4
  store i64 10, i64* %elem4_ptr
  
  ; Call sum_even_elements
  %result = call i64 @sum_even_elements(%ArrayStruct* %arr)
  
  ret i64 %result
}