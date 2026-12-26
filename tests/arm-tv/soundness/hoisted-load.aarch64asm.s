	.text
	.globl	f
	.type	f,@function
f:
	ldr	x8, [x0]
	cbz	w1, .Lno
	mov	x0, x8
	ret
.Lno:
	mov	x0, #0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
