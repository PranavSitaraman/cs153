; Helper function: returns absolute value of n
define i64 @abs(i64 %n) {
entry:
  %is_neg = icmp slt i64 %n, 0
  br i1 %is_neg, label %negate, label %return_n

negate:
  %neg = sub i64 0, %n
  ret i64 %neg

return_n:
  ret i64 %n
}

define i64 @count_absolute_repeats(i64* %arr, i64 %n) {
entry:
  %count = alloca i64
  store i64 0, i64* %count
  %i = alloca i64
  store i64 0, i64* %i
  br label %outer

outer:
  %i_val = load i64, i64* %i
  %cond1 = icmp slt i64 %i_val, %n
  br i1 %cond1, label %check_previous, label %return_count

check_previous:
  ; Check if this absolute value was already seen in arr[0..i-1]
  %k = alloca i64
  store i64 0, i64* %k
  br label %prev_loop

prev_loop:
  %k_val = load i64, i64* %k
  %i_val_check = load i64, i64* %i
  %k_lt_i = icmp slt i64 %k_val, %i_val_check
  br i1 %k_lt_i, label %check_prev_match, label %inner_init

check_prev_match:
  ; Get arr[k] and arr[i]
  %k_idx = load i64, i64* %k
  %k_ptr = getelementptr i64, i64* %arr, i64 %k_idx
  %val_k = load i64, i64* %k_ptr
  
  %i_idx_prev = load i64, i64* %i
  %i_ptr_prev = getelementptr i64, i64* %arr, i64 %i_idx_prev
  %val_i_prev = load i64, i64* %i_ptr_prev
  
  %abs_k = call i64 @abs(i64 %val_k)
  %abs_i_prev = call i64 @abs(i64 %val_i_prev)
  
  %same_abs = icmp eq i64 %abs_k, %abs_i_prev
  br i1 %same_abs, label %inc_i, label %inc_k

inc_k:
  %k_old = load i64, i64* %k
  %k_new = add i64 %k_old, 1
  store i64 %k_new, i64* %k
  br label %prev_loop

inner_init:
  ; j = i + 1
  %j = alloca i64
  %i_val2 = load i64, i64* %i
  %next_j = add i64 %i_val2, 1
  store i64 %next_j, i64* %j
  %found = alloca i64
  store i64 0, i64* %found
  br label %inner

inner:
  %j_val = load i64, i64* %j
  %cond2 = icmp slt i64 %j_val, %n
  br i1 %cond2, label %check_equal, label %check_if_found

check_equal:
  ; load arr[i]
  %i_idx = load i64, i64* %i
  %i_ptr = getelementptr i64, i64* %arr, i64 %i_idx
  %val_i = load i64, i64* %i_ptr

  ; load arr[j]
  %j_idx = load i64, i64* %j
  %j_ptr = getelementptr i64, i64* %arr, i64 %j_idx
  %val_j = load i64, i64* %j_ptr

  ; Get absolute values using helper function
  %abs_i = call i64 @abs(i64 %val_i)
  %abs_j = call i64 @abs(i64 %val_j)

  ; check if |arr[i]| == |arr[j]|
  %eq = icmp eq i64 %abs_i, %abs_j
  br i1 %eq, label %mark_found, label %inc_j

mark_found:
  store i64 1, i64* %found
  br label %inc_j

inc_j:
  %j_old = load i64, i64* %j
  %j_new = add i64 %j_old, 1
  store i64 %j_new, i64* %j
  br label %inner

check_if_found:
  %found_check = load i64, i64* %found
  %has_match = icmp eq i64 %found_check, 1
  br i1 %has_match, label %increment_count, label %inc_i

increment_count:
  %count_old = load i64, i64* %count
  %count_new = add i64 %count_old, 1
  store i64 %count_new, i64* %count
  br label %inc_i

inc_i:
  %i_old = load i64, i64* %i
  %i_new = add i64 %i_old, 1
  store i64 %i_new, i64* %i
  br label %outer

return_count:
  %result = load i64, i64* %count
  ret i64 %result
}

@test1 = global [5 x i64] [ i64 1, i64 -2, i64 3, i64 2, i64 -1 ]  ; expect 2
@test2 = global [6 x i64] [ i64 5, i64 -5, i64 5, i64 3, i64 -3, i64 1 ]  ; expect 2
@test3 = global [5 x i64] [ i64 0, i64 0, i64 3, i64 4, i64 0 ]  ; expect 1
@test4 = global [7 x i64] [ i64 -7, i64 7, i64 -7, i64 7, i64 -7, i64 7, i64 -7 ]  ; expect 1

define i64 @main(i64 %argc, i8** %argv) {
  %p1 = getelementptr [5 x i64], [5 x i64]* @test1, i64 0, i64 0
  %r1 = call i64 @count_absolute_repeats(i64* %p1, i64 5)
  
  %p2 = getelementptr [6 x i64], [6 x i64]* @test2, i64 0, i64 0
  %r2 = call i64 @count_absolute_repeats(i64* %p2, i64 6)

  %p3 = getelementptr [5 x i64], [5 x i64]* @test3, i64 0, i64 0
  %r3 = call i64 @count_absolute_repeats(i64* %p3, i64 5)

  %p4 = getelementptr [7 x i64], [7 x i64]* @test4, i64 0, i64 0
  %r4 = call i64 @count_absolute_repeats(i64* %p4, i64 7)

  %s1 = add i64 %r1, %r2
  %s2 = add i64 %s1, %r3
  %total = add i64 %s2, %r4

  ret i64 %total
}