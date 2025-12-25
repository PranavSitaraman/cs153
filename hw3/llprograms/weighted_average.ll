%value = type i64
%weight = type i64
%Item = type { %value, %weight }
%arr = type [10 x %Item]
@gbl = global %arr [ %Item { %value 36, %weight 0 },
                     %Item { %value 16, %weight 10 },
                     %Item { %value 93, %weight 9 },
                     %Item { %value 67, %weight 6 },
                     %Item { %value 18, %weight 6 },
                     %Item { %value 12, %weight 3 },
                     %Item { %value 96, %weight 8 },
                     %Item { %value 12, %weight 5 },
                     %Item { %value 83, %weight 8 },
                     %Item { %value 85, %weight 1 } ]

define i64 @find_avg(i64 %weighted_sum, i64 %total_weight) {
    %is_zero = icmp slt i64 %weighted_sum, %total_weight
    br i1 %is_zero, label %zero, label %weigh
zero:
    ret i64 0
weigh:
    %div = alloca i64
    %counter = alloca i64
    store i64 0, i64* %div
    store i64 %weighted_sum, i64* %counter
    br label %loop
loop:
    %curr = load i64, i64* %counter
    %div_one = sub i64 %curr, %total_weight
    store i64 %div_one, i64* %counter
    %curr_div = load i64, i64* %div
    %add_div = add i64 1, %curr_div
    store i64 %add_div, i64* %div

    %complete = icmp slt i64 %div_one, %total_weight
    br i1 %complete, label %return, label %loop
return:
    ret i64 %add_div
}

define i64 @main(i64 %argc, i8** %argv) {
    %weight = alloca i64
    %sum = alloca i64
    %index = alloca i64
    store i64 0, i64* %weight
    store i64 0, i64* %sum
    store i64 0, i64* %index
    br label %loop

loop:
    %curr_index = load i64, i64* %index
    %val_ptr = getelementptr %arr, %arr* @gbl, i64 0, i64 %curr_index, i64 0
    %val = load i64, i64* %val_ptr
    %wgt_ptr = getelementptr %arr, %arr* @gbl, i64 0, i64 %curr_index, i64 1
    %wgt = load i64, i64* %wgt_ptr
    %wgtd_val = mul i64 %wgt, %val

    %curr_sum = load i64, i64* %sum
    %new_sum = add i64 %wgtd_val, %curr_sum
    store i64 %new_sum, i64* %sum

    %curr_wgt = load i64, i64* %weight
    %new_wgt = add i64 %wgt, %curr_wgt
    store i64 %new_wgt, i64* %weight

    %curr_index = load i64, i64* %index
    %new_index = add i64 1, %curr_index
    store i64 %new_index, i64* %index
    %again = icmp eq i64 %new_index, 10
    br i1 %again, label %done, label %loop

done:
    %sum_arg = load i64, i64* %sum
    %wgt_arg = load i64, i64* %weight
    %avg = call i64 @find_avg(i64 %sum_arg, i64 %wgt_arg)
    ret i64 %avg
}