define i64 @find_pair(i64* %arr, i64 %n, i64 %target) {
entry:
  ; i = 0
  %i = alloca i64
  store i64 0, i64* %i
  br label %outer

outer:
  %i_val = load i64, i64* %i
  %cond1 = icmp slt i64 %i_val, %n
  br i1 %cond1, label %inner_init, label %return_zero

inner_init:
  ; j = i + 1
  %j = alloca i64
  %i_val2 = load i64, i64* %i
  %next_j = add i64 %i_val2, 1
  store i64 %next_j, i64* %j
  br label %inner

inner:
  %j_val = load i64, i64* %j
  %cond2 = icmp slt i64 %j_val, %n
  br i1 %cond2, label %check_sum, label %inc_i

check_sum:
  ; load arr[i]
  %i_idx = load i64, i64* %i
  %i_ptr = getelementptr i64, i64* %arr, i64 %i_idx
  %val_i = load i64, i64* %i_ptr

  ; load arr[j]
  %j_idx = load i64, i64* %j
  %j_ptr = getelementptr i64, i64* %arr, i64 %j_idx
  %val_j = load i64, i64* %j_ptr

  ; sum = val_i + val_j
  %sum = add i64 %val_i, %val_j
  %eq = icmp eq i64 %sum, %target
  br i1 %eq, label %found, label %inc_j

inc_j:
  %j_old = load i64, i64* %j
  %j_new = add i64 %j_old, 1
  store i64 %j_new, i64* %j
  br label %inner

inc_i:
  %i_old = load i64, i64* %i
  %i_new = add i64 %i_old, 1
  store i64 %i_new, i64* %i
  br label %outer

found:
  ret i64 1

return_zero:
  ret i64 0
}

@arr = global [4 x i64] [ i64 2, i64 7, i64 11, i64 15 ]
@arr1 = global [3 x i64] [ i64 1, i64 8, i64 5 ]
@arr2 = global [6 x i64] [ i64 4, i64 3, i64 10, i64 12, i64 7, i64 5 ]
@arr3 = global [8 x i64] [ i64 2, i64 4, i64 6, i64 8, i64 10, i64 12, i64 14, i64 16 ] ; expect 0 (no sum=5)
@arr4 = global [10 x i64] [ i64 -5, i64 3, i64 9, i64 -2, i64 7, i64 4, i64 1, i64 11, i64 0, i64 -1 ]

define i64 @main(i64 %argc, i8** %argv) {
  %p1 = getelementptr [3 x i64], [3 x i64]* @arr1, i64 0, i64 0
  %r1 = call i64 @find_pair(i64* %p1, i64 3, i64 9)
  
  %p2 = getelementptr [3 x i64], [3 x i64]* @arr1, i64 0, i64 0
  %r2 = call i64 @find_pair(i64* %p2, i64 3, i64 9)

  %p3 = getelementptr [6 x i64], [6 x i64]* @arr2, i64 0, i64 0
  %r3 = call i64 @find_pair(i64* %p3, i64 6, i64 15)

  %p4 = getelementptr [8 x i64], [8 x i64]* @arr3, i64 0, i64 0
  %r4 = call i64 @find_pair(i64* %p4, i64 8, i64 5)

  %p5 = getelementptr [10 x i64], [10 x i64]* @arr4, i64 0, i64 0
  %r5 = call i64 @find_pair(i64* %p5, i64 10, i64 6)

  %s1 = add i64 %r1, %r2
  %s2 = add i64 %s1, %r3
  %s3 = add i64 %s2, %r4
  %total = add i64 %s3, %r5

  ret i64 %total
}