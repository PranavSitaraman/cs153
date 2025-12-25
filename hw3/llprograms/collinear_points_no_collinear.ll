
%Point = type { i64, i64, i64 }

; Basic test with each triple right up front
; @points = global [10 x %Point] [
;   %Point { i64 0, i64 0, i64 0 }, 
;   %Point { i64 1, i64 1, i64 1 }, 
;   %Point { i64 2, i64 2, i64 2 }, 
;   %Point { i64 1, i64 0, i64 0 }, 
;   %Point { i64 0, i64 1, i64 0 }, 
;   %Point { i64 0, i64 0, i64 1 }, 
;   %Point { i64 2, i64 1, i64 0 }, 
;   %Point { i64 1, i64 2, i64 0 }, 
;   %Point { i64 2, i64 2, i64 0 },
;   %Point { i64 5, i64 6, i64 5 }
; ]


; Test where no collinear triple exists
@points = global [10 x %Point] [
  %Point { i64 0, i64 0, i64 0 },
  %Point { i64 3, i64 1, i64 2 },
  %Point { i64 1, i64 4, i64 2 },
  %Point { i64 5, i64 2, i64 3 },
  %Point { i64 2, i64 3, i64 7 },
  %Point { i64 4, i64 6, i64 1 },
  %Point { i64 6, i64 11, i64 4 },
  %Point { i64 7, i64 5, i64 9 },
  %Point { i64 8, i64 1, i64 8 },
  %Point { i64 9, i64 4, i64 6 }
]

; Diabolical Test where point idx 1,4, and 8 for a triple
; bcz they have the same different vector of 
; (412, -233, 116)
; @points = global [10 x %Point] [
;   %Point { i64 999999, i64 1000000, i64 1000001 },
;   %Point { i64 800000, i64 200000, i64 500000 },    ; this
;   %Point { i64 1234567, i64 765432, i64 1111111 },
;   %Point { i64 2222222, i64 3333333, i64 4444444 },
;   %Point { i64 800412, i64 199767, i64 500116 },    ; this
;   %Point { i64 1313131, i64 2323232, i64 999999 },
;   %Point { i64 777777, i64 888888, i64 999999 },
;   %Point { i64 314159, i64 271828, i64 161803 },
;   %Point { i64 800824, i64 199534, i64 500232 },    ; and this
;   %Point { i64 222210, i64 333300, i64 444490 }
; ]


define i64 @collinear(%Point* %a, %Point* %b, %Point* %c) {
  %retval = alloca i64
  %a.addr = alloca %Point*
  %b.addr = alloca %Point*
  %c.addr = alloca %Point*
  %x1 = alloca i64
  %y1 = alloca i64
  %z1 = alloca i64
  %x27 = alloca i64
  %y2 = alloca i64
  %z2 = alloca i64
  %cx = alloca i64
  %cy = alloca i64
  %cz = alloca i64
  store %Point* %a, %Point** %a.addr
  store %Point* %b, %Point** %b.addr
  store %Point* %c, %Point** %c.addr
  %0 = load %Point*, %Point** %b.addr
  %x = getelementptr %Point, %Point* %0, i32 0, i32 0
  %1 = load i64, i64* %x
  %2 = load %Point*, %Point** %a.addr
  %x2 = getelementptr %Point, %Point* %2, i32 0, i32 0
  %3 = load i64, i64* %x2
  %sub = sub i64 %1, %3
  store i64 %sub, i64* %x1
  %4 = load %Point*, %Point** %b.addr
  %y = getelementptr %Point, %Point* %4, i32 0, i32 1
  %5 = load i64, i64* %y
  %6 = load %Point*, %Point** %a.addr
  %y3 = getelementptr %Point, %Point* %6, i32 0, i32 1
  %7 = load i64, i64* %y3
  %sub4 = sub i64 %5, %7
  store i64 %sub4, i64* %y1
  %8 = load %Point*, %Point** %b.addr
  %z = getelementptr %Point, %Point* %8, i32 0, i32 2
  %9 = load i64, i64* %z
  %10 = load %Point*, %Point** %a.addr
  %z5 = getelementptr %Point, %Point* %10, i32 0, i32 2
  %11 = load i64, i64* %z5
  %sub6 = sub i64 %9, %11
  store i64 %sub6, i64* %z1
  %12 = load %Point*, %Point** %c.addr
  %x8 = getelementptr %Point, %Point* %12, i32 0, i32 0
  %13 = load i64, i64* %x8
  %14 = load %Point*, %Point** %a.addr
  %x9 = getelementptr %Point, %Point* %14, i32 0, i32 0
  %15 = load i64, i64* %x9
  %sub10 = sub i64 %13, %15
  store i64 %sub10, i64* %x27
  %16 = load %Point*, %Point** %c.addr
  %y11 = getelementptr %Point, %Point* %16, i32 0, i32 1
  %17 = load i64, i64* %y11
  %18 = load %Point*, %Point** %a.addr
  %y12 = getelementptr %Point, %Point* %18, i32 0, i32 1
  %19 = load i64, i64* %y12
  %sub13 = sub i64 %17, %19
  store i64 %sub13, i64* %y2
  %20 = load %Point*, %Point** %c.addr
  %z14 = getelementptr %Point, %Point* %20, i32 0, i32 2
  %21 = load i64, i64* %z14
  %22 = load %Point*, %Point** %a.addr
  %z15 = getelementptr %Point, %Point* %22, i32 0, i32 2
  %23 = load i64, i64* %z15
  %sub16 = sub i64 %21, %23
  store i64 %sub16, i64* %z2
  %24 = load i64, i64* %y1
  %25 = load i64, i64* %z2
  %mul = mul i64 %24, %25
  %26 = load i64, i64* %z1
  %27 = load i64, i64* %y2
  %mul17 = mul i64 %26, %27
  %sub18 = sub i64 %mul, %mul17
  store i64 %sub18, i64* %cx
  %28 = load i64, i64* %z1
  %29 = load i64, i64* %x27
  %mul19 = mul i64 %28, %29
  %30 = load i64, i64* %x1
  %31 = load i64, i64* %z2
  %mul20 = mul i64 %30, %31
  %sub21 = sub i64 %mul19, %mul20
  store i64 %sub21, i64* %cy
  %32 = load i64, i64* %x1
  %33 = load i64, i64* %y2
  %mul22 = mul i64 %32, %33
  %34 = load i64, i64* %y1
  %35 = load i64, i64* %x27
  %mul23 = mul i64 %34, %35
  %sub24 = sub i64 %mul22, %mul23
  store i64 %sub24, i64* %cz
  %36 = load i64, i64* %cx
  %cmp = icmp eq i64 %36, 0
  br i1 %cmp, label %land.lhs.true, label %if.else

land.lhs.true:                                    
  %37 = load i64, i64* %cy
  %cmp25 = icmp eq i64 %37, 0
  br i1 %cmp25, label %land.lhs.true26, label %if.else

land.lhs.true26:                                  
  %38 = load i64, i64* %cz
  %cmp27 = icmp eq i64 %38, 0
  br i1 %cmp27, label %if.then, label %if.else

if.then:                                          
  store i64 1, i64* %retval
  br label %return

if.else:                                          
  store i64 0, i64* %retval
  br label %return

return:                                           
  %39 = load i64, i64* %retval
  ret i64 %39
}


define i64 @any_collinear() {
  %retval = alloca i64
  %i = alloca i64
  %j = alloca i64
  %k = alloca i64
  store i64 0, i64* %i
  br label %for.cond

for.cond:                                         
  %0 = load i64, i64* %i
  %cmp = icmp slt i64 %0, 10
  br i1 %cmp, label %for.body, label %for.end15

for.body:                                         
  %1 = load i64, i64* %i
  %add = add i64 %1, 1
  store i64 %add, i64* %j
  br label %for.cond1

for.cond1:                                        
  %2 = load i64, i64* %j
  %cmp2 = icmp slt i64 %2, 10
  br i1 %cmp2, label %for.body3, label %for.end12

for.body3:                                        
  %3 = load i64, i64* %j
  %add4 = add i64 %3, 1
  store i64 %add4, i64* %k
  br label %for.cond5

for.cond5:                                        
  %4 = load i64, i64* %k
  %cmp6 = icmp slt i64 %4, 10
  br i1 %cmp6, label %for.body7, label %for.end

for.body7:                                        
  %5 = load i64, i64* %i
  %arrayidx = getelementptr [10 x %Point], [10 x %Point]* @points, i64 0, i64 %5
  %6 = load i64, i64* %j
  %arrayidx8 = getelementptr [10 x %Point], [10 x %Point]* @points, i64 0, i64 %6
  %7 = load i64, i64* %k
  %arrayidx9 = getelementptr [10 x %Point], [10 x %Point]* @points, i64 0, i64 %7
  %call_res = call i64 @collinear(%Point* %arrayidx, %Point* %arrayidx8, %Point* %arrayidx9)
  %tobool = icmp ne i64 %call_res, 0
  br i1 %tobool, label %if.then, label %if.end

if.then:                                          
  store i64 1, i64* %retval
  br label %return

if.end:                                           
  br label %for.inc

for.inc:                                          
  %8 = load i64, i64* %k
  %inc = add i64 %8, 1
  store i64 %inc, i64* %k
  br label %for.cond5

for.end:                                          
  br label %for.inc10

for.inc10:                                        
  %9 = load i64, i64* %j
  %inc11 = add i64 %9, 1
  store i64 %inc11, i64* %j
  br label %for.cond1

for.end12:                                        
  br label %for.inc13

for.inc13:                                        
  %10 = load i64, i64* %i
  %inc14 = add i64 %10, 1
  store i64 %inc14, i64* %i
  br label %for.cond

for.end15:                                        
  store i64 0, i64* %retval
  br label %return

return:                                           
  %11 = load i64, i64* %retval
  ret i64 %11
}


define i64 @main(i64 %argc, i8** %argv) {
  %retval = alloca i64
  %result = alloca i64
  store i64 0, i64* %retval
  %call_res = call i64 @any_collinear()
  store i64 %call_res, i64* %result
  ret i64 %call_res
}