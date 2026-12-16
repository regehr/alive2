	.attribute	4, 16
	.attribute	5, "rv64i2p1_m2p0_a2p1_f2p2_d2p2_c2p0_b1p0_v1p0_zic64b1p0_zicbom1p0_zicbop1p0_zicboz1p0_ziccamoa1p0_ziccif1p0_zicclsm1p0_ziccrse1p0_zicntr2p0_zicond1p0_zicsr2p0_zihintntl1p0_zihintpause2p0_zihpm2p0_zimop1p0_zmmul1p0_za64rs1p0_zaamo1p0_zalrsc1p0_zawrs1p0_zfa1p0_zfhmin1p0_zca1p0_zcb1p0_zcd1p0_zcmop1p0_zba1p0_zbb1p0_zbs1p0_zkt1p0_zvbb1p0_zve32f1p0_zve32x1p0_zve64d1p0_zve64f1p0_zve64x1p0_zvfhmin1p0_zvkb1p0_zvkt1p0_zvl128b1p0_zvl32b1p0_zvl64b1p0_supm1p0"
	.file	"one.ll"
	.text
	.globl	f                               # -- Begin function f
	.p2align	1
	.type	f,@function
f:                                      # @f
	.cfi_startproc
# %bb.0:
	addi	sp, sp, -16
	.cfi_def_cfa_offset 16
	.cfi_remember_state
	mv	a2, a1
	sext.w	a1, a0
	sd	a2, 0(sp)                       # 8-byte Folded Spill
	zext.w	a0, a0
	sd	a0, 8(sp)                       # 8-byte Folded Spill
	li	a0, 3
	bltu	a0, a1, .LBB0_6
# %bb.1:
	ld	a0, 8(sp)                       # 8-byte Folded Reload
	lui	a1, %hi(.LJTI0_0)
	addi	a1, a1, %lo(.LJTI0_0)
	sh2add	a0, a0, a1
	lw	a0, 0(a0)
	jr	a0
.LBB0_2:                                # %b0
	ld	a0, 0(sp)                       # 8-byte Folded Reload
	addiw	a0, a0, 3
	addi	sp, sp, 16
	.cfi_def_cfa_offset 0
	ret
.LBB0_3:                                # %b1
	.cfi_restore_state
	.cfi_remember_state
	ld	a0, 0(sp)                       # 8-byte Folded Reload
	addiw	a0, a0, -10
	addi	sp, sp, 16
	.cfi_def_cfa_offset 0
	ret
.LBB0_4:                                # %b2
	.cfi_restore_state
	.cfi_remember_state
	ld	a0, 0(sp)                       # 8-byte Folded Reload
	xori	a0, a0, 17
	addi	sp, sp, 16
	.cfi_def_cfa_offset 0
	ret
.LBB0_5:                                # %b3
	.cfi_restore_state
	.cfi_remember_state
	ld	a0, 0(sp)                       # 8-byte Folded Reload
	ori	a0, a0, 24
	addi	sp, sp, 16
	.cfi_def_cfa_offset 0
	ret
.LBB0_6:                                # %d
	.cfi_restore_state
	li	a0, -1
	addi	sp, sp, 16
	.cfi_def_cfa_offset 0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
	.type	.LJTI0_0,@object
.LJTI0_0:
	.word	.LBB0_2
	.word	.LBB0_3
	.word	.LBB0_4
	.word	.LBB0_5
	.size	.LJTI0_0, 16
                                        # -- End function
	.section	".note.GNU-stack","",@progbits
