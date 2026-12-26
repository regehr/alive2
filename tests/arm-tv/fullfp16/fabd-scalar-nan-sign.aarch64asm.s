	.text
	.globl	f
	.type	f,@function
f:
	mov w8, #0xfe05
	dup v0.8h, w8
	fmov h1, #1.0
	fabd h0, h0, h1
	fmov x0, d0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
