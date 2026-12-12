	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	eor x0, x1, #0xff00ff00ff00ff00
	ret
