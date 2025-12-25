%point = type { i64, i64 }

@p1 = global %point { i64 4, i64 3 }
@p2 = global %point { i64 5, i64 11 }
@p3 = global %point { i64 1, i64 1 }
@p4 = global %point { i64 0, i64 0 }
@result_storage = global i64 0

define i64 @distance_squared(%point* %p) {
  %x_ptr = getelementptr %point, %point* %p, i32 0, i32 0
  %y_ptr = getelementptr %point, %point* %p, i32 0, i32 1
  %x = load i64, i64* %x_ptr
  %y = load i64, i64* %y_ptr
  %x2 = mul i64 %x, %x
  %y2 = mul i64 %y, %y
  %result = add i64 %x2, %y2
  ret i64 %result
}

define i64 @distance_between_points(%point* %p1, %point* %p2) {
  %x1_ptr = getelementptr %point, %point* %p1, i32 0, i32 0
  %y1_ptr = getelementptr %point, %point* %p1, i32 0, i32 1
  %x1 = load i64, i64* %x1_ptr
  %y1 = load i64, i64* %y1_ptr
  
  %x2_ptr = getelementptr %point, %point* %p2, i32 0, i32 0
  %y2_ptr = getelementptr %point, %point* %p2, i32 0, i32 1
  %x2 = load i64, i64* %x2_ptr
  %y2 = load i64, i64* %y2_ptr
  
  %dx = sub i64 %x1, %x2
  %dy = sub i64 %y1, %y2
  %dx2 = mul i64 %dx, %dx
  %dy2 = mul i64 %dy, %dy
  %result = add i64 %dx2, %dy2
  ret i64 %result
}

define i64 @find_closest_to_p4() {
  %dist1 = call i64 @distance_between_points(%point* @p1, %point* @p4)
  %dist2 = call i64 @distance_between_points(%point* @p2, %point* @p4)
  %dist3 = call i64 @distance_between_points(%point* @p3, %point* @p4)
  
  %closer_12 = icmp slt i64 %dist1, %dist2
  br i1 %closer_12, label %check_1_vs_3, label %check_2_vs_3

check_1_vs_3:
  %closer_13 = icmp slt i64 %dist1, %dist3
  br i1 %closer_13, label %return_p1, label %return_p3

check_2_vs_3:
  %closer_23 = icmp slt i64 %dist2, %dist3
  br i1 %closer_23, label %return_p2, label %return_p3

return_p1:
  ret i64 1

return_p2:
  ret i64 2

return_p3:
  ret i64 3
}

define i64 @main(i64 %argc, i8** %arcv) {
  %closest_point = call i64 @find_closest_to_p4()
  ret i64 %closest_point
}