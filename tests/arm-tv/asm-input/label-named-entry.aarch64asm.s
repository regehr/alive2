	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cbz	x0, entry
	ret
entry:
	mov	x0, #1
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
