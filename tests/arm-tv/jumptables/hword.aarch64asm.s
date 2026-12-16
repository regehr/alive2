	.file	"one.ll"
	.text
	.globl	f                               // -- Begin function f
	.p2align	2
	.type	f,@function
f:                                      // @f
	.cfi_startproc
// %bb.0:
	cmp	w0, #3
	b.hi	.LBB0_6
// %bb.1:
	mov	w8, w0
	adrp	x9, .LJTI0_0
	add	x9, x9, :lo12:.LJTI0_0
	adr	x10, .LBB0_2
	ldrh	w11, [x9, x8, lsl #1]
	add	x10, x10, x11, lsl #2
	br	x10
.LBB0_2:                                // %b0
	add	w0, w1, #3
	ret
.LBB0_3:                                // %b2
	mov	w8, #17                         // =0x11
	eor	w0, w1, w8
	ret
	.p2align	11
.LBB0_4:                                // %b3
	orr	w0, w1, #0x18
	ret
.LBB0_5:                                // %b1
	sub	w0, w1, #10
	ret
.LBB0_6:
	mov	w0, #-1                         // =0xffffffff
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc
	.section	.rodata,"a",@progbits
	.p2align	1
.LJTI0_0:
	.hword	(.LBB0_2-.LBB0_2)>>2
	.hword	(.LBB0_5-.LBB0_2)>>2
	.hword	(.LBB0_3-.LBB0_2)>>2
	.hword	(.LBB0_4-.LBB0_2)>>2
                                        // -- End function
	.section	".note.GNU-stack","",@progbits
