	.text
	.globl	f
	.type	f,@function
f:
	mov	x8, #0x1000000
	msr	fpcr, x8
	fadd	s0, s0, s1
	ret
.Lfunc_end0:
	.size	f, .-f
