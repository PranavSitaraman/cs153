define i64 @main(i64 %argc, i8** %argv) {
entry:
  %acc = alloca i64
  store i64 0, i64* %acc

  %c1 = icmp eq i64 5, 5      ; +10
  br i1 %c1, label %t1, label %f1
t1:
  %v1 = load i64, i64* %acc
  %n1 = add i64 %v1, 10
  store i64 %n1, i64* %acc
  br label %join1
f1:
  br label %join1
join1:

  %c2 = icmp ne i64 3, 3      ; +0
  br i1 %c2, label %t2, label %f2
t2:
  %v2 = load i64, i64* %acc
  %n2 = add i64 %v2, 99
  store i64 %n2, i64* %acc
  br label %join2
f2:
  br label %join2
join2:

  %c3 = icmp sgt i64 9, 1     ; +20
  br i1 %c3, label %t3, label %f3
t3:
  %v3 = load i64, i64* %acc
  %n3 = add i64 %v3, 20
  store i64 %n3, i64* %acc
  br label %join3
f3:
  br label %join3
join3:

  %c4 = icmp slt i64 -1, -2   ; false -> +0
  br i1 %c4, label %t4, label %f4
t4:
  %v4 = load i64, i64* %acc
  %n4 = add i64 %v4, 1000
  store i64 %n4, i64* %acc
  br label %join4
f4:
  br label %join4
join4:

  %c5 = icmp sle i64 7, 7     ; +30
  br i1 %c5, label %t5, label %f5
t5:
  %v5 = load i64, i64* %acc
  %n5 = add i64 %v5, 30
  store i64 %n5, i64* %acc
  br label %join5
f5:
  br label %join5
join5:

  %c6 = icmp sge i64 0, -1    ; +13
  br i1 %c6, label %t6, label %f6
t6:
  %v6 = load i64, i64* %acc
  %n6 = add i64 %v6, 13
  store i64 %n6, i64* %acc
  br label %join6
f6:
  br label %join6
join6:
  %res = load i64, i64* %acc
  ret i64 %res
}
