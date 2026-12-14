	.text
	.globl	dnan                            # -- Begin function dnan
	.p2align	1
	.type	dnan,@function
dnan:                                   # @dnan
# %bb.0:
	addi	sp, sp, -16
	sd	ra, 8(sp)                       # 8-byte Folded Spill
	call	__truncdfbf2
	fmv.x.w	a0, fa0
	ld	ra, 8(sp)                       # 8-byte Folded Reload
	addi	sp, sp, 16
	ret
.Lfunc_end0:
	.size	dnan, .Lfunc_end0-dnan
                                        # -- End function
