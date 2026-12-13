	.text
	.globl	f
	.type	f,@function
f:
	.cfi_startproc
	.cfi_remember_state
	.cfi_adjust_cfa_offset 16
	.cfi_def_cfa_register x29
	.cfi_restore_state
	ret
	.cfi_endproc
