	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, p
	add	x8, x8, :lo12:p
	ldrb w0, [x8, #3]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.section .rodata
	.p2align 3
p:
	.byte 1
	.p2align 3, 0xaa
	.byte 2
