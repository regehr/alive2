	.text
	.globl	f
	.type	f,@function
f:
	.inst 0x91000400 // add x0, x0, #1
	ret
