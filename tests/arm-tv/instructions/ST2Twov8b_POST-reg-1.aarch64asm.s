	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st2 { v0.8b, v1.8b }, [x0], x1
	ret
	.size	f, .-f
