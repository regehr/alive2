	.text
	.globl	f
	.type	f,@function
f:
	ldr	x8, [x0]
	str	x8, [x0]
	mov	x0, x8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
