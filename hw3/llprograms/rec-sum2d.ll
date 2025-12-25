; Sums positive entries in a 2D array using recursion instead of for loops

@M = global [3 x [4 x i64]]
  [ [4 x i64] [ i64 5, i64 -2, i64 7, i64 0 ],
    [4 x i64] [ i64 -3, i64 4, i64 -1, i64 6 ],
    [4 x i64] [ i64 9, i64 -8, i64 -2, i64 1 ] ]

; recurisvely sums for a row
define i64 @sum_pos_row_rec(i64* %base, i64 %len, i64 %idx) {
entry:
  %done = icmp eq i64 %idx, %len
  br i1 %done, label %retzero, label %recurse

retzero:
  ret i64 0

recurse:
  %elemPtr = getelementptr i64, i64* %base, i64 %idx
  %x = load i64, i64* %elemPtr

  %idx.next = add i64 %idx, 1
  %tail = call i64 @sum_pos_row_rec(i64* %base, i64 %len, i64 %idx.next)

  %pos = icmp sgt i64 %x, 0
  br i1 %pos, label %addpos, label %ret_tail

addpos:
  %res = add i64 %tail, %x
  ret i64 %res

ret_tail:
  ret i64 %tail
}

; recursively processes rows
define i64 @sum_pos_rows_rec([3 x [4 x i64]]* %Mptr, i64 %nrows, i64 %r) {
entry:
  %done = icmp eq i64 %r, %nrows
  br i1 %done, label %retzero, label %recurse

retzero:
  ret i64 0

recurse:
  %rowptr_arr = getelementptr [3 x [4 x i64]], [3 x [4 x i64]]* %Mptr, i64 0, i64 %r
  %rowbase = getelementptr [4 x i64], [4 x i64]* %rowptr_arr, i64 0, i64 0

  %part = call i64 @sum_pos_row_rec(i64* %rowbase, i64 4, i64 0)

  %r.next = add i64 %r, 1
  %tail = call i64 @sum_pos_rows_rec([3 x [4 x i64]]* %Mptr, i64 %nrows, i64 %r.next)

  %res = add i64 %part, %tail
  ret i64 %res
}

; main function that just calls the recursion
define i64 @main(i64 %argc, i8** %argv) {
entry:
  %ans = call i64 @sum_pos_rows_rec([3 x [4 x i64]]* @M, i64 3, i64 0)
  ret i64 %ans
}
