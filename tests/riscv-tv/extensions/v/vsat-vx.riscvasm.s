.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vsaddu.vx v10, v8, a3
addi t0, a0, 0
vse16.v v10, (t0)
vsadd.vx v10, v8, a3
addi t0, a0, 4
vse16.v v10, (t0)
vssubu.vx v10, v8, a3
addi t0, a0, 8
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
