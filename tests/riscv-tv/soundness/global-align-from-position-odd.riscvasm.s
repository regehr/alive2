.text
.globl test
.type test,@function
test:
lui a0, %hi(q)
addi a0, a0, %lo(q)
vsetivli zero, 4, e16, mf2, ta, ma
vle16.v v8, (a0)
ret
.Lfunc_end0:
.size test,.-test

.section .rodata
.p2align 3
p:
.byte 1
.size p, 1
q:
.half 5
.half 6
.half 7
.half 8
.size q, 8
