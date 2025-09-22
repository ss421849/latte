declare void @printString(i8*)
declare void @printInt(i32)
declare i8* @concat(i8*, i8*)
declare i8* @readString()
declare i32 @readInt()

@str28 = private unnamed_addr constant [6 x i8] c"false\00"
@str26 = private unnamed_addr constant [5 x i8] c"true\00"
@str22 = private unnamed_addr constant [14 x i8] c"concatenation\00"
@str20 = private unnamed_addr constant [2 x i8] c" \00"
@str19 = private unnamed_addr constant [7 x i8] c"string\00"

define i32 @main() {
entry:
	%u0 = sub i32 0, 23
	%add1 = add i32 56, %u0
	call void @printInt(i32 %add1)
	%b3 = sub i32 56, %u0
	call void @printInt(i32 %b3)
	%b5 = mul i32 56, %u0
	call void @printInt(i32 %b5)
	%b7 = sdiv i32 45, 2
	call void @printInt(i32 %b7)
	%b9 = srem i32 78, 3
	call void @printInt(i32 %b9)
	%b11 = sub i32 56, %u0
	%add12 = add i32 56, %u0
	%b13 = icmp sgt i32 %b11, %add12
	call void @printBool(i1 %b13)
	%b15 = sdiv i32 56, %u0
	%b16 = mul i32 56, %u0
	%b17 = icmp sle i32 %b15, %b16
	call void @printBool(i1 %b17)
	%str19 = getelementptr inbounds [7 x i8], [7 x i8]* @str19, i32 0, i32 0
	%str20 = getelementptr inbounds [2 x i8], [2 x i8]* @str20, i32 0, i32 0
	%add21 = call i8* @concat(i8* %str19, i8* %str20)
	%str22 = getelementptr inbounds [14 x i8], [14 x i8]* @str22, i32 0, i32 0
	%add23 = call i8* @concat(i8* %add21, i8* %str22)
	call void @printString(i8* %add23)
	ret i32 0
}

define void @printBool(i1 %b25) {
entry:
	br i1 %b25, label %if0, label %if0.else
if0:
	%str26 = getelementptr inbounds [5 x i8], [5 x i8]* @str26, i32 0, i32 0
	call void @printString(i8* %str26)
	ret void
if0.else:
	%str28 = getelementptr inbounds [6 x i8], [6 x i8]* @str28, i32 0, i32 0
	call void @printString(i8* %str28)
	ret void
}


