	.text
	.globl	f
	.type	f,@function
f:
	mov	x0, #1
	b	#8
	mov	x0, #0
	ret
.Lfunc_end0:
	.size	f, .-f
