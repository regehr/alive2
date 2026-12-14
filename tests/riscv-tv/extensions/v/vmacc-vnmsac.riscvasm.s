.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vmv.v.v v10, v9
vmacc.vv v10, v8, v8
addi t0, a0, 0
vse16.v v10, (t0)
vmv.v.v v10, v9
vmacc.vx v10, a3, v8
addi t0, a0, 4
vse16.v v10, (t0)
vmv.v.v v10, v9
vnmsac.vv v10, v8, v8
addi t0, a0, 8
vse16.v v10, (t0)
vmv.v.v v10, v9
vnmsac.vx v10, a3, v8
addi t0, a0, 12
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
