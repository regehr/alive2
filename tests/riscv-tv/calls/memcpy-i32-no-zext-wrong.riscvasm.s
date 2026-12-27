	.text
	.file	1 "foo.ll"
	.globl	f
	.type	f,@function
f:
	.loc 1 1 0
	li	a2, 1
	slli	a2, a2, 32
	addi	a2, a2, 1000
	tail	memcpy
	.size	f, .-f
