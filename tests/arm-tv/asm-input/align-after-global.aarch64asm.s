	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, p
	add	x8, x8, :lo12:p
	ldrb w0, [x8, #1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.section .rodata
	.p2align 3
p:
	.byte 1
	.byte 2
	.p2align 4
q:
	.byte 3
