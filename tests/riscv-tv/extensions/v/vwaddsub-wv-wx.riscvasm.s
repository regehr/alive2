.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e32, m1, ta, ma
vle32.v v12, (a4)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vwaddu.wx v10, v12, a3
addi t0, a0, 0
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwadd.wv v10, v12, v8
addi t0, a0, 8
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwsubu.wv v10, v12, v8
addi t0, a0, 16
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
ret
.Lfunc_end0:
.size test,.-test
