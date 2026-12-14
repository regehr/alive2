.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e32, m1, ta, ma
vle32.v v12, (a4)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vmv1r.v v10, v12
vwmaccu.vv v10, v9, v8
addi t0, a0, 0
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vmv1r.v v10, v12
vwmaccu.vx v10, a3, v8
addi t0, a0, 8
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vmv1r.v v10, v12
vwmacc.vv v10, v9, v8
addi t0, a0, 16
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vmv1r.v v10, v12
vwmacc.vx v10, a3, v8
addi t0, a0, 24
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vmv1r.v v10, v12
vwmaccsu.vv v10, v9, v8
addi t0, a0, 32
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
vmv1r.v v10, v12
vwmaccsu.vx v10, a3, v8
addi t0, a0, 40
vsetivli zero, 2, e32, m1, ta, ma
vse32.v v10, (t0)
vsetivli zero, 2, e16, m1, ta, ma
ret
.Lfunc_end0:
.size test,.-test
