declare void @printString(i8*)
declare void @printInt(i32)
declare i8* @concat(i8*, i8*)
declare i8* @readString()
declare i32 @readInt()


define i32 @ev(i32 %y2) {
entry:
	%b3 = icmp sgt i32 %y2, 0
	br i1 %b3, label %if0, label %if0.else
if0:
	%b4 = sub i32 %y2, 2
	%ev5 = call i32 @ev(i32 %b4)
	ret i32 %ev5
if0.else:
	%b6 = icmp slt i32 %y2, 0
	br i1 %b6, label %if1, label %if1.else
if1:
	ret i32 0
if1.else:
	ret i32 1
}

define i32 @main() {
entry:
	%ev0 = call i32 @ev(i32 17)
	call void @printInt(i32 %ev0)
	ret i32 0
}


