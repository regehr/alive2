	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov w1, #-1
	str q0, [x0, w1, sxtw #4]
	ret
	.size	f, .-f
