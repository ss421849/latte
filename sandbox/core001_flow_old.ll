declare void @printString(i8*)
declare void @printInt(i32)
declare i8* @concat(i8*, i8*)
declare i8* @readString()
declare i32 @readInt()

@str53 = private unnamed_addr constant [1 x i8] c"\00"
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
	%p6 = phi i32[%h42, %entry]
	ret i32 %p5
if5.end:
	%p7 = phi i32[%p5, %if5], [%l41, %entry]
	%p8 = phi i32[%p6, %if5], [%h42, %entry]
	%b44 = icmp sgt i32 %p7, %p8
	br i1 %b44, label %if6, label %if6.end
if6:
	%p9 = phi i32[%p7, %if5.end]
	%p10 = phi i32[%p8, %if5.end]
	ret i32 1
if6.end:
	%p11 = phi i32[%p9, %if6], [%p7, %if5.end]
	%p12 = phi i32[%p10, %if6], [%p8, %if5.end]
	call void @concat(i32 %p11, i32 %p12)
	%b46 = sdiv i32 %add45, 2
	%ifac2f47 = call i32 @ifac2f(i32 %p11, i32 %b46)
	%add48 = add i32 %b46, 1
	%ifac2f49 = call i32 @ifac2f(i32 %add48, i32 %p12)
	%b50 = mul i32 %ifac2f47, %ifac2f49
	ret i32 %b50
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
	%p13 = phi i32[%b11, %while0.body], [10, %entry]
	%p14 = phi i32[%b10, %while0.body], [1, %entry]
	%b9 = icmp sgt i32 %p13, 0
	br i1 %b9, label %while0.body, label %while0.end
while0.body:
	%p15 = phi i32[%p13, %while0.cond]
	%p16 = phi i32[%p14, %while0.cond]
	%b10 = mul i32 %p16, %p15
	%b11 = sub i32 %p15, 1
	br label %while0.cond
while0.end:
	%p17 = phi i32[%p14, %while0.cond]
	call void @printInt(i32 %p17)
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
	%p18 = phi i32[%n29, %entry]
	%b31 = sub i32 %p18, 1
	%nfac32 = call i32 @nfac(i32 %b31)
	%b33 = mul i32 %p18, %nfac32
	ret i32 %b33
if3.end:
	ret void
}

define i32 @nfac(i32 %n34) {
entry:
	%b35 = icmp ne i32 %n34, 0
	br i1 %b35, label %if4, label %if4.else
if4:
	%p19 = phi i32[%n34, %entry]
	%b36 = sub i32 %p19, 1
	%mfac37 = call i32 @mfac(i32 %b36)
	%b38 = mul i32 %mfac37, %p19
	ret i32 %b38
if4.else:
	ret i32 1
if4.end:
	ret void
}

define i8* @repStr(i8* %s51, i32 %n52) {
entry:
	%str53 = getelementptr inbounds [1 x i8], [1 x i8]* @str53, i32 0, i32 0
	br label %while7.cond
while7.cond:
	%p20 = phi i8*[%p24, %while7.body], [%s51, %entry]
	%p21 = phi i32[%p25, %while7.body], [%n52, %entry]
	%p22 = phi i8*[%add55, %while7.body], [%str53, %entry]
	%p23 = phi i32[%add56, %while7.body], [0, %entry]
	%b54 = icmp slt i32 %p23, %p21
	br i1 %b54, label %while7.body, label %while7.end
while7.body:
	%p24 = phi i8*[%p20, %while7.cond]
	%p25 = phi i32[%p21, %while7.cond]
	%p26 = phi i8*[%p22, %while7.cond]
	%p27 = phi i32[%p23, %while7.cond]
	call void @concat(i8* %p26, i8* %p24)
	call void @concat(i32 %p27, i32 1)
	br label %while7.cond
while7.end:
	%p28 = phi i8*[%p22, %while7.cond]
	ret i8* %p28
}

define i32 @rfac(i32 %n24) {
entry:
	%b25 = icmp eq i32 %n24, 0
	br i1 %b25, label %if2, label %if2.else
if2:
	ret i32 1
if2.else:
	%p29 = phi i32[%n24, %entry]
	%b26 = sub i32 %p29, 1
	%rfac27 = call i32 @rfac(i32 %b26)
	%b28 = mul i32 %p29, %rfac27
	ret i32 %b28
if2.end:
	ret void
}


