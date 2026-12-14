.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
addi t1, a1, 4
vle16.v v9, (t1)
li t0, 8
vssseg2e16.v v8, (a0), t0
ret
.Lfunc_end0:
.size test,.-test
