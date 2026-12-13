	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	stp	x29, x30, [sp, #-16]!
	adrp	x8, gv
	add	x8, x8, :lo12:gv
	blr	x8
	ldp	x29, x30, [sp], #16
	ret
	.size	f, .-f
