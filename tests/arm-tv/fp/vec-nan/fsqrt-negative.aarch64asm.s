	.text
	.globl	f
	.type	f,@function
f:
	fmov	v0.2s, #-1.0
	fsqrt	v0.2s, v0.2s
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
