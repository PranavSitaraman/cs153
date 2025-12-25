%struct.Node = type { %struct.Node*, %struct.Node*, i64 }

@leaf1 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 1 }
@leaf2 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 3 }
@inner1 = global %struct.Node { %struct.Node* @leaf1, %struct.Node* @leaf2, i64 2}
@leaf3 = global %struct.Node { %struct.Node* null, %struct.Node* null, i64 5 }
@inner2 = global %struct.Node { %struct.Node* @leaf3, %struct.Node* null, i64 6 }
@root = global %struct.Node { %struct.Node* @inner1, %struct.Node* @inner2, i64 4 }
@init = global i64 1

define i64 @enumerate_tree(%struct.Node* %t, i64* %i) {
    %1 = icmp eq %struct.Node* %t, null
    br i1 %1, label %isnull, label %left
isnull:
    ret i64 0
left:
    %2 = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 0
    %3 = load %struct.Node*, %struct.Node** %2
    %4 = call i64 @enumerate_tree(%struct.Node* %3, i64* %i)
    %5 = icmp eq i64 %4, 0
    br i1 %5, label %curr, label %bad
curr:
    %6 = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 2
    %7 = load i64, i64* %6
    %8 = load i64, i64* %i
    %9 = add i64 1, %8
    store i64 %9, i64* %i
    %10 = icmp eq i64 %7, %8
    br i1 %10, label %right, label %bad
right:
    %11 = getelementptr %struct.Node, %struct.Node* %t, i32 0, i32 1
    %12 = load %struct.Node*, %struct.Node** %11
    %13 = call i64 @enumerate_tree(%struct.Node* %12, i64* %i)
    ret i64 %13
bad:
    ret i64 1
}

define i64 @main(i64 %argc, i8** %argv) {
    %1 = call i64 @enumerate_tree(%struct.Node* @root, i64* @init)
    ret i64 %1
}
