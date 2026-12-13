	.text
	.globl	f
	.type	f,@function
f:
	cbz x0, 1f
	ret
	nop
"#fallthrough1":
1:
	ret
