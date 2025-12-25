%struct.TreeNode = type { i64, %struct.TreeNode*, %struct.TreeNode* }

@test1_tree1 = global %struct.TreeNode { i64 1, %struct.TreeNode* null, %struct.TreeNode* null }
@test1_tree2 = global %struct.TreeNode { i64 2, %struct.TreeNode* null, %struct.TreeNode* null }
@test2_tree1 = global %struct.TreeNode { i64 2, %struct.TreeNode* null, %struct.TreeNode* null }
@test2_tree2 = global %struct.TreeNode { i64 1, %struct.TreeNode* null, %struct.TreeNode* null }
@test3_tree1 = global %struct.TreeNode { i64 3, %struct.TreeNode* @test1_tree1, %struct.TreeNode* @test2_tree1 }
@test3_tree2 = global %struct.TreeNode { i64 3, %struct.TreeNode* @test2_tree2, %struct.TreeNode* @test1_tree2 }

define i64 @identical_trees(%struct.TreeNode* %tree1, %struct.TreeNode* %tree2) {
    %1 = icmp eq %struct.TreeNode* %tree1, null
    %2 = icmp eq %struct.TreeNode* %tree2, null
    br i1 %1, label %if_tree1_null, label %if_tree1_not_null

if_tree1_null:
    br i1 %2, label %both_null, label %one_null

if_tree1_not_null:
    br i1 %2, label %one_null, label %both_not_null

both_null:
    ret i64 1
one_null:
    ret i64 0

both_not_null:
    %3 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree1, i32 0, i32 0
    %val1 = load i64, i64* %3
    %4 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree2, i32 0, i32 0
    %val2 = load i64, i64* %4
    %vals_equal = icmp eq i64 %val1, %val2
    br i1 %vals_equal, label %check_left, label %not_equal

check_left:
    %5 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree1, i32 0, i32 1
    %left1 = load %struct.TreeNode*, %struct.TreeNode** %5
    %6 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree2, i32 0, i32 1
    %left2 = load %struct.TreeNode*, %struct.TreeNode** %6
    %left_equal = call i64 @identical_trees(%struct.TreeNode* %left1, %struct.TreeNode* %left2)
    %left_equal_bool = icmp eq i64 %left_equal, 1
    br i1 %left_equal_bool, label %check_right, label %not_equal

check_right:
    %7 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree1, i32 0, i32 2
    %right1 = load %struct.TreeNode*, %struct.TreeNode** %7
    %8 = getelementptr %struct.TreeNode, %struct.TreeNode* %tree2, i32 0, i32 2
    %right2 = load %struct.TreeNode*, %struct.TreeNode** %8
    %right_equal = call i64 @identical_trees(%struct.TreeNode* %right1, %struct.TreeNode* %right2)
    ret i64 %right_equal

not_equal:
    ret i64 0
}

define i64 @main(i64 %argc, i8** %argv) {
    %1 = call i64 @identical_trees(%struct.TreeNode* @test3_tree1, %struct.TreeNode* @test3_tree2)
    ret i64 %1
}
