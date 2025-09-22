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
	%b10 = icmp slt i32 #Dummy3, #Dummy1
	br i1 %b10, label %while0.body, label %while0.end
while0.body:
	#Dummy-1 = add void #Dummy2, #Dummy0
	#Dummy-2 = add void #Dummy3, 1
	br label %while0.cond
while0.end:
	ret #Dummy2
}


