	.text
	.file 1 "recursive-tail-jump.riscvasm.ll"
	.globl f
	.type f,@function
f:
	beqz a0, .La
	addi a0, a0, -1
	addi a1, a1, 3
	.loc 1 6 0
	j f
.La:
	mv a0, a1
	ret
.Lfunc_end0:
	.size f, .Lfunc_end0-f
