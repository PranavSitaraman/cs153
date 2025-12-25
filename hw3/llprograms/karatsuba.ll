; Depth-limited Karatsuba multiplication with argument parsing.
; karatsuba <a> <b> <depth> [expected]

define i64 @parse_dec(i8* %str_base, i64 %offset) {
entry:
  %value = alloca i64
  %i = alloca i64
  store i64 0, i64* %value
  store i64 %offset, i64* %i
  br label %loop

loop:
  %pos = load i64, i64* %i
  %acc = load i64, i64* %value
  
  ; Calculate word index and byte offset
  %index = lshr i64 %pos, 3
  %offset = and i64 %pos, 7
  
  %base = bitcast i8* %str_base to i64*
  %ptr = getelementptr i64, i64* %base, i64 %index
  %word = load i64, i64* %ptr
  
  ; Extract byte
  %bit_shift = shl i64 %offset, 3
  %shifted = lshr i64 %word, %bit_shift
  %byte = and i64 %shifted, 255
  
  ; Check null
  %is_null = icmp eq i64 %byte, 0
  br i1 %is_null, label %done, label %check_char

check_char:
  %ge_zero = icmp sge i64 %byte, 48   ; '0' = 48
  %le_nine = icmp sle i64 %byte, 57   ; '9' = 57
  %is_digit = and i1 %ge_zero, %le_nine
  br i1 %is_digit, label %use_digit, label %done

use_digit:
  ; Convert ASCII digit to numeric value
  %digit = sub i64 %byte, 48
  %times_10 = mul i64 %acc, 10
  %new = add i64 %times_10, %digit
  store i64 %new, i64* %value
  
  %next = add i64 %pos, 1
  store i64 %next, i64* %i
  br label %loop

done:
  %result = load i64, i64* %value
  ret i64 %result
}

; Convert decimal string to i64
define i64 @atoi64(i8* %str) {
entry:
  ; Check for minus sign
  %ptr = bitcast i8* %str to i64*
  %word = load i64, i64* %ptr
  %neg = and i64 %word, 255
  %is_minus = icmp eq i64 %neg, 45   ; '-' = 45
  br i1 %is_minus, label %neg, label %pos

pos:
  %pos_val = call i64 @parse_dec(i8* %str, i64 0)
  ret i64 %pos_val

neg:
  %mag = call i64 @parse_dec(i8* %str, i64 1)
  %neg_val = sub i64 0, %mag
  ret i64 %neg_val
}

define i64 @karat(i64 %a, i64 %b, i64 %d) {
entry:
  ; Use mult for base case
  %depth_end = icmp sle i64 %d, 0
  br i1 %depth_end, label %base, label %split

base:
  %prod = mul i64 %a, %b
  ret i64 %prod

split:
  ; Split each 64-bit number into 32-bit halves
  %a0 = and i64 %a, 4294967295   ; 2^32-1 mask
  %a1 = lshr i64 %a, 32
  %b0 = and i64 %b, 4294967295   ; 2^32-1 mask
  %b1 = lshr i64 %b, 32
  
  ; Recursive computation
  %d1 = sub i64 %d, 1
  %z0 = call i64 @karat(i64 %a0, i64 %b0, i64 %d1)
  %z1 = call i64 @karat(i64 %a1, i64 %b1, i64 %d1)
  
  ; Cross term (a0 + a1) * (b0 + b1)
  %t1 = add i64 %a0, %a1
  %t2 = add i64 %b0, %b1
  %z2 = call i64 @karat(i64 %t1, i64 %t2, i64 %d1)
  
  ; Compute middle coefficient a0 * b1 + a1 * b0
  %mid0 = sub i64 %z2, %z0
  %mid1 = sub i64 %mid0, %z1
  %mid_shift = shl i64 %mid1, 32
  
  %res = add i64 %mid_shift, %z0
  ret i64 %res
}

; main()
;  argv[1] : first operand (a)
;  argv[2] : second operand (b)
;  argv[3] : recursion depth (d)
;  argv[4] : optional expected answer for verification
;   - If argv[4] provided: returns 0 if result matches, 1 if mismatch
;   - Otherwise: returns the multiplication result (modulo 256)
define i64 @main(i64 %argc, i8** %argv) {
entry:
  ; Require 4 arguments (program name + 3 parameters)
  %required = icmp sge i64 %argc, 4
  br i1 %required, label %parse_args, label %failure

parse_args:
  ; a = atoi64(argv[1])
  %a_gep = getelementptr i8*, i8** %argv, i32 1
  %a_ptr = load i8*, i8** %a_gep
  %a_val = call i64 @atoi64(i8* %a_ptr)

  ; b = atoi64(argv[2])
  %b_gep = getelementptr i8*, i8** %argv, i32 2
  %b_ptr = load i8*, i8** %b_gep
  %b_val = call i64 @atoi64(i8* %b_ptr)

  ; d = atoi64(argv[3])
  %d_gep = getelementptr i8*, i8** %argv, i32 3
  %d_ptr = load i8*, i8** %d_gep
  %d_val = call i64 @atoi64(i8* %d_ptr)

  %result = call i64 @karat(i64 %a_val, i64 %b_val, i64 %d_val)
  
  %verification = icmp sge i64 %argc, 5
  br i1 %verification, label %verify, label %result

verify:
  ; expected = atoi64(argv[4])
  %exp_gep = getelementptr i8*, i8** %argv, i32 4
  %exp_ptr = load i8*, i8** %exp_gep
  %exp_val = call i64 @atoi64(i8* %exp_ptr)
  
  %matches = icmp eq i64 %result, %exp_val
  br i1 %matches, label %success, label %failure

success:
  ret i64 0

failure:
  ret i64 1

result:
  ret i64 %result
}
