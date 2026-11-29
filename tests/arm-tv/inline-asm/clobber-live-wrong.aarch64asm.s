	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mul	x9, x0, x1
	//APP
	mov	x9, #0
	add	x0, x0, x9
	//NO_APP
	add	x0, x0, x9
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
