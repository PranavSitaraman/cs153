; max_index(long* arr, long n)
define i64 @max_index(i64* %0, i64 %1) {
  %max_idx = alloca i64                     ; long max_idx = 0;
  store i64 0, i64* %max_idx
  %ptr_i = alloca i64                       ; long i = 1;
  store i64 1, i64* %ptr_i
  %3 = icmp sgt i64 %1, 1                   ; if (n <= 1) return max_idx;
  %4 = add i64 %1, 0 ; pad the numbers
  %5 = add i64 %1, 0 ; pad the numbers
  br i1 %3, label %loop, label %return
return:
  %rval = load i64, i64* %max_idx
  ret i64 %rval                             ; return max_idx
loop:                                          ; loop {
  %6 = load i64, i64* %ptr_i
  %7 = load i64, i64* %max_idx
  %8 = getelementptr i64, i64* %0, i64 %6   ;   long v9 = arr[i];
  %9 = load i64, i64* %8
  %10 = getelementptr i64, i64* %0, i64 %7  ;   long v11 = arr[max_idx];
  %11 = load i64, i64* %10
  %12 = icmp sgt i64 %9, %11                ;   if (v9 > v11) goto %update_max;
  br i1 %12, label %update_max, label %loop_end
loop_end:
  %13 = add i64 %6, 1                       ;   i++;
  store i64 %13, i64* %ptr_i
  %14 = icmp eq i64 %13, %1                 ;   if (i == n) return max_idx;
  br i1 %14, label %return, label %loop             ; }
update_max:
  store i64 %6, i64* %max_idx               ; max_idx = i; goto %loop_end;
  br label %loop_end
}

; selection_sort(long* arr, long n)
define void @selection_sort(i64* %0, i64 %1) {
  %ptr_n = alloca i64                         ; long n = n;
  %3 = sub i64 %1, 1                          ; n--
  store i64 %3, i64* %ptr_n
  %4 = icmp sgt i64 %3, 0                     ; if (n <= 0) return;
  %5 = add i64 %3, 0 ; pad the numbers
  %6 = add i64 %3, 0 ; pad the numbers
  br i1 %4, label %loop, label %return
return:
  ret void
loop:                                            ; loop {
  %7 = load i64, i64* %ptr_n
  %8 = add i64 %7, 1                          ;   long midx = max_index(arr, n + 1);
  %9 = call i64 @max_index(i64* %0, i64 %8)
  %10 = getelementptr i64, i64* %0, i64 %7    ;   long* p1 = &arr[n];
  %11 = load i64, i64* %10                    ;   long v1 = *p1;
  %12 = getelementptr i64, i64* %0, i64 %9    ;   long* p2 = &arr[midx];
  %13 = load i64, i64* %12                    ;   long v2 = *p2;
  store i64 %13, i64* %10                     ;   *p1 = v2;
  store i64 %11, i64* %12                     ;   *p2 = v1;
  %14 = sub i64 %7, 1                         ;   n--;
  store i64 %14, i64* %ptr_n
  %15 = icmp sgt i64 %14, 0                   ; if (n <= 0) return;
  br i1 %15, label %loop, label %return
}

@data = global [5 x i64] [i64 64, i64 25, i64 12, i64 22, i64 11]
define i64 @main(i64 %argc, i8** %arcv) {
  %ptr_data = getelementptr [5 x i64], [5 x i64]* @data, i64 0, i64 0
  call void @selection_sort(i64* %ptr_data, i64 5)
  %ptr_i = alloca i64
  store i64 1, i64* %ptr_i
  %1 = add i64 %argc, 0 ; pad the numbers
  %2 = add i64 %argc, 0 ; pad the numbers
  br label %loop_body
loop:                                                ; preds = %4
  %3 = add i64 %5, 1
  store i64 %3, i64* %ptr_i
  %4 = icmp eq i64 %3, 5
  br i1 %4, label %ret_pass, label %loop_body
loop_body:                                                ; preds = %1, %ptr_i
  %5 = load i64, i64* %ptr_i
  %6 = sub i64 %5, 1
  %7 = getelementptr [5 x i64], [5 x i64]* @data, i64 0, i64 %6
  %8 = load i64, i64* %7
  %9 = getelementptr [5 x i64], [5 x i64]* @data, i64 0, i64 %5
  %10 = load i64, i64* %9
  %11 = icmp sgt i64 %8, %10
  br i1 %11, label %ret_fail, label %loop
ret_fail:                                               ; preds = %1, %4
  ret i64 1
ret_pass:
  ret i64 0
}