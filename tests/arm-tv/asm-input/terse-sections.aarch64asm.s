	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	add	w0, w0, #1
	.section	.debug_abbrev,"",@progbits
	.byte	1
	.text
	nop
	.pushsection	.debug_info,"",@progbits
	.byte	2
	.popsection
	mov	w1, w2
	.section	.debug_str,"",@progbits
	.byte	3
	.previous
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
