	.text
	.globl	f
	.type	f,@function
f:
	mov w8, #0x2345
	movk w8, #0xffc1, lsl #16
	dup v0.4s, w8
	fmov s1, #1.0
	fabd s0, s0, s1
	fmov x0, d0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
