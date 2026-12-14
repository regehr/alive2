	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	.cfi_escape 0x0f, 0x05, 0x8f, 0x00
	ret
	.size	f, .-f
	.cfi_endproc
