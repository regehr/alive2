	.text
	.globl	f
	.type	f,@function
f:
	stnp x1, x2, [x0, #-8]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
