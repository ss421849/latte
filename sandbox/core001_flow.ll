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
	%p0 = phi i32[%b22, %while1.body], [1, %entry]
	%p1 = phi i32[%b23, %while1.body], [%a20, %entry]
	%b21 = icmp sgt i32 %p1, 0
	br i1 %b21, label %while1.body, label %while1.end
while1.body:
	%p2 = phi i32[%p0, %while1.cond]
	%p3 = phi i32[%p1, %while1.cond]
	%b22 = mul i32 %p2, %p3
	%b23 = sub i32 %p3, 1
	br label %while1.cond
while1.end:
	%p4 = phi i32[%p0, %while1.cond]
	ret i32 %p4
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
	%p5 = phi i32[%l41, %entry]
	ret i32 %p5
if5.end:
	%p6 = phi i32[%l41, %entry]
	%p7 = phi i32[%h42, %entry]
	%b44 = icmp sgt i32 %p6, %p7
	br i1 %b44, label %if6, label %if6.end
if6:
	ret i32 1
if6.end:
	%p8 = phi i32[%p6, %if5.end]
	%p9 = phi i32[%p7, %if5.end]
	%add_1 = add i32 %p8, %p9
	%b45 = sdiv i32 %add_1, 2
	%ifac2f46 = call i32 @ifac2f(i32 %p8, i32 %b45)
	%add47 = add i32 %b45, 1
	%ifac2f48 = call i32 @ifac2f(i32 %add47, i32 %p9)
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
	%p10 = phi i32[%b11, %while0.body], [10, %entry]
	%p11 = phi i32[%b10, %while0.body], [1, %entry]
	%b9 = icmp sgt i32 %p10, 0
	br i1 %b9, label %while0.body, label %while0.end
while0.body:
	%p12 = phi i32[%p10, %while0.cond]
	%p13 = phi i32[%p11, %while0.cond]
	%b10 = mul i32 %p13, %p12
	%b11 = sub i32 %p12, 1
	br label %while0.cond
while0.end:
	%p14 = phi i32[%p11, %while0.cond]
	call void @printInt(i32 %p14)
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
	%p15 = phi i32[%n29, %entry]
	%b31 = sub i32 %p15, 1
	%nfac32 = call i32 @nfac(i32 %b31)
	%b33 = mul i32 %p15, %nfac32
	ret i32 %b33
}

define i32 @nfac(i32 %n34) {
entry:
	%b35 = icmp ne i32 %n34, 0
	br i1 %b35, label %if4, label %if4.else
if4:
	%p16 = phi i32[%n34, %entry]
	%b36 = sub i32 %p16, 1
	%mfac37 = call i32 @mfac(i32 %b36)
	%b38 = mul i32 %mfac37, %p16
	ret i32 %b38
if4.else:
	ret i32 1
}

define i8* @repStr(i8* %s50, i32 %n51) {
entry:
	%str52 = getelementptr inbounds [1 x i8], [1 x i8]* @str52, i32 0, i32 0
	br label %while7.cond
while7.cond:
	%p17 = phi i8*[%p21, %while7.body], [%s50, %entry]
	%p18 = phi i32[%p22, %while7.body], [%n51, %entry]
	%p19 = phi i8*[%add_2, %while7.body], [%str52, %entry]
	%p20 = phi i32[%add_3, %while7.body], [0, %entry]
	%b53 = icmp slt i32 %p20, %p18
	br i1 %b53, label %while7.body, label %while7.end
while7.body:
	%p21 = phi i8*[%p17, %while7.cond]
	%p22 = phi i32[%p18, %while7.cond]
	%p23 = phi i8*[%p19, %while7.cond]
	%p24 = phi i32[%p20, %while7.cond]
	%add_2 = call i8* @concat(i8* %p23, i8* %p21)
	%add_3 = add i32 %p24, 1
	br label %while7.cond
while7.end:
	%p25 = phi i8*[%p19, %while7.cond]
	ret i8* %p25
}

define i32 @rfac(i32 %n24) {
entry:
	%b25 = icmp eq i32 %n24, 0
	br i1 %b25, label %if2, label %if2.else
if2:
	ret i32 1
if2.else:
	%p26 = phi i32[%n24, %entry]
	%b26 = sub i32 %p26, 1
	%rfac27 = call i32 @rfac(i32 %b26)
	%b28 = mul i32 %p26, %rfac27
	ret i32 %b28
}


