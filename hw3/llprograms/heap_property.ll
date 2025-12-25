%struct.Node = type { %struct.Node*, %struct.Node*, i64 }

@n11 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 5 }
@n12 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 6 }
@n1  = global %struct.Node { %struct.Node* @n12, %struct.Node* @n11, i64 10 }
@n21 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 7 }
@n22 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 21 }
@n2  = global %struct.Node { %struct.Node* @n22, %struct.Node* @n21, i64 20 }
@n   = global %struct.Node { %struct.Node* @n1,  %struct.Node* @n2,  i64 100 }

; returns 0 if heap property holds, else 1
define i64 @maintains_heap_property(%struct.Node* %t) {
  ; if (t == null) return 0
  %isnull = icmp eq %struct.Node* %t, null
  br i1 %isnull, label %ok, label %check_left

ok:
  ret i64 0

check_left:
  ; left = t->left
  %t_left_ptr = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 0
  %left = load %struct.Node*, %struct.Node** %t_left_ptr
  %left_not_null = icmp ne %struct.Node* %left, null
  br i1 %left_not_null, label %cmp_left, label %recurse_left

cmp_left:
  ; parent value
  %t_val_ptr = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 2
  %t_val = load i64, i64* %t_val_ptr
  ; left value
  %l_val_ptr = getelementptr %struct.Node, %struct.Node* %left, i32 0, i32 2
  %l_val = load i64, i64* %l_val_ptr
  ; if (t->val < left->val) bad
  %badL = icmp slt i64 %t_val, %l_val
  br i1 %badL, label %bad, label %recurse_left

recurse_left:
  ; check left subtree
  %rl = call i64 @maintains_heap_property(%struct.Node* %left)
  %rl_ok = icmp eq i64 %rl, 0
  br i1 %rl_ok, label %check_right, label %bad

check_right:
  ; right = t->right
  %t_right_ptr = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 1
  %right = load %struct.Node*, %struct.Node** %t_right_ptr
  %right_not_null = icmp ne %struct.Node* %right, null
  br i1 %right_not_null, label %cmp_right, label %recurse_right

cmp_right:
  ; reuse t->val
  %t_val2 = load i64, i64* %t_val_ptr
  ; right value
  %r_val_ptr = getelementptr %struct.Node, %struct.Node* %right, i32 0, i32 2
  %r_val = load i64, i64* %r_val_ptr
  ; if (t->val < right->val) bad
  %badR = icmp slt i64 %t_val2, %r_val
  br i1 %badR, label %bad, label %recurse_right

recurse_right:
  ; check right subtree
  %rr = call i64 @maintains_heap_property(%struct.Node* %right)
  %rr_ok = icmp eq i64 %rr, 0
  br i1 %rr_ok, label %good, label %bad

good:
  ret i64 0

bad:
  ret i64 1
}

define i64 @main(i64 %argc, i8** %argv) {
  %res = call i64 @maintains_heap_property(%struct.Node* @n)
  ret i64 %res
}
