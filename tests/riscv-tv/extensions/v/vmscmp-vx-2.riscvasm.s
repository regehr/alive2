.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vmsle.vx v0, v8, a3
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 0
vse16.v v10, (t0)
vmsleu.vx v0, v8, a3
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 4
vse16.v v10, (t0)
vmsgt.vx v0, v8, a3
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 8
vse16.v v10, (t0)
vmsgtu.vx v0, v8, a3
vmv.v.i v10, 0
vmerge.vim v10, v10, 1, v0
addi t0, a0, 12
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
