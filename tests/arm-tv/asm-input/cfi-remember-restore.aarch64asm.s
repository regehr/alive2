	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	.cfi_def_cfa_offset 16
	.cfi_remember_state
	.cfi_def_cfa_offset 48
	.cfi_restore_state
	ret
	.size	f, .-f
	.cfi_endproc
