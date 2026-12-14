	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, p
	add	x8, x8, :lo12:p
	ldrb	w0, [x8]
	ret
	.size	f, .-f
	.section .rodata
p:
	.byte 5
	.section .comment
	.zero 4
