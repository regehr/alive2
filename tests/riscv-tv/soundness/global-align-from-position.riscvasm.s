.text
.globl test
.type test,@function
test:
lui a0, %hi(.LCPI0_1)
addi a0, a0, %lo(.LCPI0_1)
vsetivli zero, 4, e16, mf2, ta, ma
vle16.v v8, (a0)
ret
.Lfunc_end0:
.size test,.-test

.section .rodata.cst8,"aM",@progbits,8
.p2align 3
.type .LCPI0_0,@object
.LCPI0_0:
.half 1
.half 2
.half 3
.half 4
.size .LCPI0_0, 8
.type .LCPI0_1,@object
.LCPI0_1:
.half 5
.half 6
.half 7
.half 8
.size .LCPI0_1, 8
