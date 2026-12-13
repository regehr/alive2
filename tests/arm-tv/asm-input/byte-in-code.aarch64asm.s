	.text
	.globl	f
	.type	f,@function
f:
	.byte 0x00, 0x04, 0x00, 0x91 // add x0, x0, #1
	ret
