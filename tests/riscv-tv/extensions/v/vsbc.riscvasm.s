.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vmslt.vv v0, v8, v9
vsbc.vvm v10, v8, v9, v0
addi t0, a0, 0
vse16.v v10, (t0)
vmslt.vv v0, v8, v9
vsbc.vxm v10, v8, a3, v0
addi t0, a0, 4
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
