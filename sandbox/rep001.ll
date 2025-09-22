declare void @printString(i8*)
declare void @printInt(i32)
declare i8* @concat(i8*, i8*)
declare i8* @readString()
declare i32 @readInt()

@str9 = private unnamed_addr constant [1 x i8] c"\00"
@str5 = private unnamed_addr constant [9 x i8] c"/* world\00"
@str3 = private unnamed_addr constant [9 x i8] c"hello */\00"
@str0 = private unnamed_addr constant [2 x i8] c"=\00"

define i32 @main() {
entry:
	%str0 = getelementptr inbounds [2 x i8], [2 x i8]* @str0, i32 0, i32 0
	%repStr1 = call i8* @repStr(i8* %str0, i32 60)
	call void @printString(i8* %repStr1)
	%str3 = getelementptr inbounds [9 x i8], [9 x i8]* @str3, i32 0, i32 0
	call void @printString(i8* %str3)
	%str5 = getelementptr inbounds [9 x i8], [9 x i8]* @str5, i32 0, i32 0
	call void @printString(i8* %str5)
	ret i32 0
}

define i8* @repStr(i8* %s7, i32 %n8) {
entry:
	%str9 = getelementptr inbounds [1 x i8], [1 x i8]* @str9, i32 0, i32 0
	br label %while0.cond
while0.cond:
	%p0 = phi i8*[%p4, %while0.body], [%s7, %entry]
	%p1 = phi i32[%p5, %while0.body], [%n8, %entry]
	%p2 = phi i8*[%add_1, %while0.body], [%str9, %entry]
	%p3 = phi i32[%add_2, %while0.body], [0, %entry]
	%b10 = icmp slt i32 %p3, %p1
	br i1 %b10, label %while0.body, label %while0.end
while0.body:
	%p4 = phi i8*[%p0, %while0.cond]
	%p5 = phi i32[%p1, %while0.cond]
	%p6 = phi i8*[%p2, %while0.cond]
	%p7 = phi i32[%p3, %while0.cond]
	%add_1 = call i8* @concat(i8* %p6, i8* %p4)
	%add_2 = add i32 %p7, 1
	br label %while0.cond
while0.end:
	%p8 = phi i8*[%p2, %while0.cond]
	ret i8* %p8
}


