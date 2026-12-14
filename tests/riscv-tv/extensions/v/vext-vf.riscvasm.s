.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e8, m1, ta, ma
vle8.v v8, (a1)
vsetivli zero, 2, e16, m1, ta, ma
vsext.vf2 v9, v8
vsetivli zero, 2, e32, m1, ta, ma
vzext.vf2 v10, v9
vse32.v v10, (a0)
vzext.vf4 v10, v8
addi t0, a0, 8
vse32.v v10, (t0)
vsext.vf2 v10, v9
addi t0, a0, 16
vse32.v v10, (t0)
vsetivli zero, 2, e64, m1, ta, ma
vsext.vf8 v10, v8
addi t0, a0, 24
vse64.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
