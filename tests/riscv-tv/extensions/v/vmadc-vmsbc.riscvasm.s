.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vmslt.vv v0, v8, v9
vmadc.vvm v1, v8, v9, v0
vmmv.m v0, v1
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 0
vse16.v v10, (t0)
vmslt.vv v0, v8, v9
vmadc.vxm v1, v8, a3, v0
vmmv.m v0, v1
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 4
vse16.v v10, (t0)
vmslt.vv v0, v8, v9
vmadc.vim v1, v8, -7, v0
vmmv.m v0, v1
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 8
vse16.v v10, (t0)
vmsbc.vv v1, v8, v9
vmmv.m v0, v1
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 12
vse16.v v10, (t0)
vmsbc.vx v1, v8, a3
vmmv.m v0, v1
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 16
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
