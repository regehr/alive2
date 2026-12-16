	.file	"one.ll"
	.text
	.globl	f                               // -- Begin function f
	.p2align	2
	.type	f,@function
f:                                      // @f
	.cfi_startproc
// %bb.0:
	sub	sp, sp, #32
	.cfi_def_cfa_offset 32
	str	w1, [sp, #12]                   // 4-byte Spill
	mov	w8, #17                         // =0x11
	str	w8, [sp, #16]                   // 4-byte Spill
	mov	w8, #-1                         // =0xffffffff
	str	w8, [sp, #20]                   // 4-byte Spill
	add	w8, w0, #0
	mov	w9, w8
                                        // kill: def $x9 killed $w9
	str	x9, [sp, #24]                   // 8-byte Spill
	subs	w8, w8, #3
	b.hi	.LBB0_6
// %bb.1:
	ldr	x11, [sp, #24]                  // 8-byte Reload
	adrp	x10, .LJTI0_0
	add	x10, x10, :lo12:.LJTI0_0
.Ltmp1:
	adr	x8, .Ltmp1
	ldrsw	x9, [x10, x11, lsl #2]
	add	x8, x8, x9
	br	x8
.LBB0_2:                                // %b0
	ldr	w8, [sp, #12]                   // 4-byte Reload
	add	w0, w8, #3
	add	sp, sp, #32
	ret
.LBB0_3:                                // %b1
	ldr	w8, [sp, #12]                   // 4-byte Reload
	subs	w0, w8, #10
	add	sp, sp, #32
	ret
.LBB0_4:                                // %b2
	ldr	w8, [sp, #12]                   // 4-byte Reload
	ldr	w9, [sp, #16]                   // 4-byte Reload
	eor	w0, w8, w9
	add	sp, sp, #32
	ret
.LBB0_5:                                // %b3
	ldr	w8, [sp, #12]                   // 4-byte Reload
	orr	w0, w8, #0x18
	add	sp, sp, #32
	ret
.LBB0_6:                                // %d
	ldr	w0, [sp, #20]                   // 4-byte Reload
	add	sp, sp, #32
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.LJTI0_0:
	.word	.LBB0_2-.Ltmp1
	.word	.LBB0_3-.Ltmp1
	.word	.LBB0_4-.Ltmp1
	.word	.LBB0_5-.Ltmp1
                                        // -- End function
	.section	".note.GNU-stack","",@progbits
