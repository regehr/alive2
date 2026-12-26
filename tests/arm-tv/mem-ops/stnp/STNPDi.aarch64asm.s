	.text
	.globl	f
	.type	f,@function
f:
	stnp d0, d1, [x0, #-8]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
