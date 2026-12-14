	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld2 { v0.8b, v1.8b }, [x0], x1
	sub v0.8b, v0.8b, v1.8b
	ret
	.size	f, .-f
