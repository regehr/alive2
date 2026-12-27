	.text
	.file	1 "foo.ll"
	.globl	f
	.type	f,@function
f:
	str x30, [sp, #-16]!
	sub sp, sp, #16
	mov x0, #0
	mov x1, #0
	mov x2, #0
	mov x3, #0
	mov x4, #0
	mov x5, #0
	mov x6, #0
	mov x7, #0
	mov w9, #255
	str w9, [sp]
	.loc 1 1 0
	bl g
	add sp, sp, #16
	ldr x30, [sp], #16
	ret
	.size	f, .-f
