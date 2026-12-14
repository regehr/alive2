.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vwaddu.vx v10, v8, a3
addi t0, a0, 0
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwadd.vx v10, v8, a3
addi t0, a0, 8
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwsubu.vv v10, v8, v9
addi t0, a0, 16
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwsubu.vx v10, v8, a3
addi t0, a0, 24
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwsub.vv v10, v8, v9
addi t0, a0, 32
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vwsub.vx v10, v8, a3
addi t0, a0, 40
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
ret
.Lfunc_end0:
.size test,.-test
