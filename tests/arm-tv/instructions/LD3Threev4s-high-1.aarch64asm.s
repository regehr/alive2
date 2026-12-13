	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld3 { v29.4s, v30.4s, v31.4s }, [x0]
	mov v0.16b, v30.16b
	ret
	.size	f, .-f
