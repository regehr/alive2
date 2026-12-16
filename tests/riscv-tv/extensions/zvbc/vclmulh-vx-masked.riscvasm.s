.option arch, +zvbc
.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e64, m1, ta, mu
vle64.v v8, (a1)
vle64.v v9, (a2)
vmv.v.i v0, 1
li a3, 2
vclmulh.vx v9, v8, a3, v0.t
vse64.v v9, (a0)
ret
.Lfunc_end0:
.size test,.-test
