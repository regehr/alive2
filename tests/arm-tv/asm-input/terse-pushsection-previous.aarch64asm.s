	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.section	.debug_abbrev,"",@progbits
	.byte	1
	.text
	.pushsection	.debug_info,"",@progbits
	.byte	2
	.previous
	add	w0, w0, #1
	.popsection
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
