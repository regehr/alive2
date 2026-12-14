	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	.cfi_def_cfa_offset 32
	.cfi_escape 0x10, 0x13, 0x02, 0x8f, 0x00
	ret
	.size	f, .-f
	.cfi_endproc
