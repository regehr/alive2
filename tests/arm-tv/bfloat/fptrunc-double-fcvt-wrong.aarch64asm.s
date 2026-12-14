	.text
	.globl	f                               // -- Begin function f
	.p2align	2
	.type	f,@function
f:                                      // @f
// %bb.0:
	fcvt	s0, d0
	mov	w8, #32767                      // =0x7fff
	fmov	w9, s0
	ubfx	w10, w9, #16, #1
	add	w8, w9, w8
	add	w8, w10, w8
	lsr	w8, w8, #16
	fmov	s0, w8
                                        // kill: def $h0 killed $h0 killed $s0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
                                        // -- End function
