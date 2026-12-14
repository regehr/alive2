	.text
	.globl	nan                             # -- Begin function nan
	.p2align	1
	.type	nan,@function
nan:                                    # @nan
# %bb.0:
	addi	sp, sp, -16
	sd	ra, 8(sp)                       # 8-byte Folded Spill
	call	__truncsfbf2
	fmv.x.w	a0, fa0
	ld	ra, 8(sp)                       # 8-byte Folded Reload
	addi	sp, sp, 16
	ret
.Lfunc_end0:
	.size	nan, .Lfunc_end0-nan
                                        # -- End function
