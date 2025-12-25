@data = global [30 x i64] [ i64 80, i64 117, i64 116, i64 32, i64 116, i64 104, i64 101, i64 32, i64 105, i64 110, i64 116, i64 101, i64 114, i64 112, i64 114, i64 101, i64 116, i64 101, i64 114, i64 32, i64 105, i64 110, i64 32, i64 116, i64 104, i64 101, i64 32, i64 98, i64 97, i64 103 ]

define i64 @mod255(i64 %x) {
entry:
  %r = srem i64 %x, 255
  ret i64 %r
}

define i64 @fletcher16(i64* %arr, i64 %len) {
entry:
  %i = alloca i64
  %sum1 = alloca i64
  %sum2 = alloca i64
  store i64 0, i64* %i
  store i64 0, i64* %sum1
  store i64 0, i64* %sum2
  br label %loop
loop:
  %i.val = load i64, i64* %i
  %cmp = icmp slt i64 %i.val, %len
  br i1 %cmp, label %body, label %done
body:
  %elem.ptr = getelementptr i64, i64* %arr, i64 %i.val
  %b = load i64, i64* %elem.ptr
  %sum1.old = load i64, i64* %sum1
  %sum1.tmp = add i64 %sum1.old, %b
  %sum1.new = call i64 @mod255(i64 %sum1.tmp)
  store i64 %sum1.new, i64* %sum1
  %sum2.old = load i64, i64* %sum2
  %sum2.tmp = add i64 %sum2.old, %sum1.new
  %sum2.new = call i64 @mod255(i64 %sum2.tmp)
  store i64 %sum2.new, i64* %sum2
  %i.next = add i64 %i.val, 1
  store i64 %i.next, i64* %i
  br label %loop
done:
  %s1 = load i64, i64* %sum1
  %s2 = load i64, i64* %sum2
  %hi = shl i64 %s2, 8
  %res = add i64 %hi, %s1
  ret i64 %res
}

define i64 @main() {
entry:
  %p0 = getelementptr [30 x i64], [30 x i64]* @data, i64 0, i64 0
  %r = call i64 @fletcher16(i64* %p0, i64 30)
  ret i64 %r
}

