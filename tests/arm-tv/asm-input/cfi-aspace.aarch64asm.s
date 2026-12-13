	.text
	.globl	f
	.type	f,@function
f:
	.cfi_startproc
	.cfi_llvm_def_aspace_cfa x29, 16, 1
	ret
	.cfi_endproc
