	.file	"SCVTFUWDri.aarch64.ll"
	.text
	.globl	_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE
	.p2align	2
	.type	_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE,@function
_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE:
.Lfunc_begin0:
	.cfi_startproc
	.file	1 "." "foo.ll"
	.loc	1 2 0 prologue_end
	mov	x0, xzr
	.loc	1 1 0
	scvtf	d0, wzr
	.loc	1 2 0
	ret
.Ltmp0:
.Lfunc_end0:
	.size	_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE, .Lfunc_end0-_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE
	.cfi_endproc

	.section	.debug_abbrev,"",@progbits
	.byte	1
	.byte	17
	.byte	1
	.byte	37
	.byte	14
	.byte	19
	.byte	5
	.byte	3
	.byte	14
	.byte	16
	.byte	23
	.byte	27
	.byte	14
	.ascii	"\264B"
	.byte	25
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	0
	.byte	0
	.byte	2
	.byte	46
	.byte	0
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	64
	.byte	24
	.byte	3
	.byte	14
	.byte	39
	.byte	25
	.byte	63
	.byte	25
	.byte	0
	.byte	0
	.byte	0
	.section	.debug_info,"",@progbits
.Lcu_begin0:
	.word	.Ldebug_info_end0-.Ldebug_info_start0
.Ldebug_info_start0:
	.hword	4
	.word	.debug_abbrev
	.byte	8
	.byte	1
	.word	.Linfo_string0
	.hword	2
	.word	.Linfo_string1
	.word	.Lline_table_start0
	.word	.Linfo_string2

	.xword	.Lfunc_begin0
	.word	.Lfunc_end0-.Lfunc_begin0
	.byte	2
	.xword	.Lfunc_begin0
	.word	.Lfunc_end0-.Lfunc_begin0
	.byte	1
	.byte	111
	.word	.Linfo_string3


	.byte	0
.Ldebug_info_end0:
	.section	.debug_str,"MS",@progbits,1
.Linfo_string0:
	.asciz	"backend-tv"
.Linfo_string1:
	.asciz	"foo.ll"
.Linfo_string2:
	.asciz	"."
.Linfo_string3:
	.asciz	"_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE"
	.section	.debug_pubnames,"",@progbits
	.word	.LpubNames_end0-.LpubNames_start0
.LpubNames_start0:
	.hword	2
	.word	.Lcu_begin0
	.word	62
	.word	42
	.asciz	"_ZN11xercesc_2_722XMLAbstractDoubleFloatC2EPNS_13MemoryManagerE"
	.word	0
.LpubNames_end0:
	.section	.debug_pubtypes,"",@progbits
	.word	.LpubTypes_end0-.LpubTypes_start0
.LpubTypes_start0:
	.hword	2
	.word	.Lcu_begin0
	.word	62
	.word	0
.LpubTypes_end0:
	.section	".note.GNU-stack","",@progbits
	.section	.debug_line,"",@progbits
.Lline_table_start0:
