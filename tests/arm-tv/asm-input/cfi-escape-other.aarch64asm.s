	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	.cfi_escape 0x2e, 0x10
	ret
	.size	f, .-f
	.cfi_endproc
