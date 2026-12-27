	.text
	.globl	test
	.type	test,@function
test:
	ldrb w0, [sp]
	ret
	.size	test, .-test
