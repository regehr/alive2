	.text
	.globl	f
	.type	f,@function
f:
	mov x8, #0x2345
	movk x8, #0xfff8, lsl #48
	fmov d0, x8
	fmov d1, #1.0
	fabd d0, d0, d1
	fmov x0, d0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
