declare void @printString(i8*)
declare void @printInt(i32)
declare i8* @concat(i8*, i8*)
declare i8* @readString()
declare i32 @readInt()

@str52 = private unnamed_addr constant [1 x i8] c"\00"
@str18 = private unnamed_addr constant [9 x i8] c"/* world\00"
@str16 = private unnamed_addr constant [9 x i8] c"hello */\00"
@str13 = private unnamed_addr constant [2 x i8] c"=\00"
@str8 = private unnamed_addr constant [1 x i8] c"\00"

define i32 @fac(i32 %a20) {
entry:
	br label %while1.cond
while1.cond:
	%b21 = icmp sgt i32 #Dummy5, 0
	br i1 %b21, label %while1.body, label %while1.end
while1.body:
	%b22 = mul i32 #Dummy4, #Dummy5
	%b23 = sub i32 #Dummy5, 1
	br label %while1.cond
while1.end:
	ret #Dummy4
}

define i32 @ifac(i32 %n39) {
entry:
	%ifac2f40 = call i32 @ifac2f(i32 1, i32 %n39)
	ret i32 %ifac2f40
}

define i32 @ifac2f(i32 %l41, i32 %h42) {
entry:
	%b43 = icmp eq i32 %l41, %h42
	br i1 %b43, label %if5, label %if5.end
if5:
	ret #Dummy10
if5.end:
	%b44 = icmp sgt i32 #Dummy10, #Dummy11
	br i1 %b44, label %if6, label %if6.end
if6:
	ret i32 1
if6.end:
	#Dummy-1 = add void #Dummy10, #Dummy11
	%b45 = sdiv i32 #Dummy-1, 2
	%ifac2f46 = call i32 @ifac2f(#Dummy10, i32 %b45)
	%add47 = add i32 %b45, 1
	%ifac2f48 = call i32 @ifac2f(i32 %add47, #Dummy11)
	%b49 = mul i32 %ifac2f46, %ifac2f48
	ret i32 %b49
}

define i32 @main() {
entry:
	%fac0 = call i32 @fac(i32 10)
	call void @printInt(i32 %fac0)
	%rfac2 = call i32 @rfac(i32 10)
	call void @printInt(i32 %rfac2)
	%mfac4 = call i32 @mfac(i32 10)
	call void @printInt(i32 %mfac4)
	%ifac6 = call i32 @ifac(i32 10)
	call void @printInt(i32 %ifac6)
	%str8 = getelementptr inbounds [1 x i8], [1 x i8]* @str8, i32 0, i32 0
	br label %while0.cond
while0.cond:
	%b9 = icmp sgt i32 #Dummy1, 0
	br i1 %b9, label %while0.body, label %while0.end
while0.body:
	%b10 = mul i32 #Dummy2, #Dummy1
	%b11 = sub i32 #Dummy1, 1
	br label %while0.cond
while0.end:
	call void @printInt(#Dummy2)
	%str13 = getelementptr inbounds [2 x i8], [2 x i8]* @str13, i32 0, i32 0
	%repStr14 = call i8* @repStr(i8* %str13, i32 60)
	call void @printString(i8* %repStr14)
	%str16 = getelementptr inbounds [9 x i8], [9 x i8]* @str16, i32 0, i32 0
	call void @printString(i8* %str16)
	%str18 = getelementptr inbounds [9 x i8], [9 x i8]* @str18, i32 0, i32 0
	call void @printString(i8* %str18)
	ret i32 0
}

define i32 @mfac(i32 %n29) {
entry:
	%b30 = icmp eq i32 %n29, 0
	br i1 %b30, label %if3, label %if3.else
if3:
	ret i32 1
if3.else:
	%b31 = sub i32 #Dummy7, 1
	%nfac32 = call i32 @nfac(i32 %b31)
	%b33 = mul i32 #Dummy7, %nfac32
	ret i32 %b33
if3.end:
	ret void
}

define i32 @nfac(i32 %n34) {
entry:
	%b35 = icmp ne i32 %n34, 0
	br i1 %b35, label %if4, label %if4.else
if4:
	%b36 = sub i32 #Dummy8, 1
	%mfac37 = call i32 @mfac(i32 %b36)
	%b38 = mul i32 %mfac37, #Dummy8
	ret i32 %b38
if4.else:
	ret i32 1
if4.end:
	ret void
}

define i8* @repStr(i8* %s50, i32 %n51) {
entry:
	%str52 = getelementptr inbounds [1 x i8], [1 x i8]* @str52, i32 0, i32 0
	br label %while7.cond
while7.cond:
	%b53 = icmp slt i32 #Dummy16, #Dummy14
	br i1 %b53, label %while7.body, label %while7.end
while7.body:
	#Dummy-2 = add void #Dummy15, #Dummy13
	#Dummy-3 = add void #Dummy16, 1
	br label %while7.cond
while7.end:
	ret #Dummy15
}

define i32 @rfac(i32 %n24) {
entry:
	%b25 = icmp eq i32 %n24, 0
	br i1 %b25, label %if2, label %if2.else
if2:
	ret i32 1
if2.else:
	%b26 = sub i32 #Dummy6, 1
	%rfac27 = call i32 @rfac(i32 %b26)
	%b28 = mul i32 #Dummy6, %rfac27
	ret i32 %b28
if2.end:
	ret void
}


