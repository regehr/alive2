	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.sleb128 1
	ret
	.size	f, .-f
