.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e8, m1, ta, ma
vle8.v v8, (a1)
vle8.v v9, (a2)
vremu.vv v10, v8, v9
addi t0, a0, 0
vse8.v v10, (t0)
vremu.vx v10, v8, a3
addi t0, a0, 2
vse8.v v10, (t0)
vrem.vx v10, v8, a3
addi t0, a0, 4
vse8.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
