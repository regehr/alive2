	.text
	.globl	f
	.type	f,@function
f:
	movi	d0, #0
	fdiv	v0.2s, v0.2s, v0.2s
	fmov	x0, d0
	ret
.Lfunc_end0:
	.size	f, .-f
