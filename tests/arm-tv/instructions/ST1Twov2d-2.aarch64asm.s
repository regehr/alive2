	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sub sp, sp, #32
	movi v0.2d, #0
	movi v1.2d, #0xffffffffffffffff
	st1 { v0.2d, v1.2d }, [sp]
	ldr x0, [sp, #8]
	add sp, sp, #32
	ret
	.size	f, .-f
