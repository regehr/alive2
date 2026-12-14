	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov v31.16b, v0.16b
	mov v0.16b, v1.16b
	st2 { v31.4s, v0.4s }, [x0]
	ret
	.size	f, .-f
