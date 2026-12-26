	.text
	.file 1 "recursive-tail-wrong.aarch64asm.ll"
	.globl f
	.type f,@function
f:
	cbz x0, .La
	sub x0, x0, #1
	add x1, x1, #4
	.loc 1 6 0
	b f
.La:
	mov x0, x1
	ret
.Lfunc_end0:
	.size f, .Lfunc_end0-f
