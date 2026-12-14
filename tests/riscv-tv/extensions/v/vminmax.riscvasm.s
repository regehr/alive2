.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vmin.vv v10, v8, v9
addi t0, a0, 0
vse16.v v10, (t0)
vminu.vv v10, v8, v9
addi t0, a0, 4
vse16.v v10, (t0)
vminu.vx v10, v8, a3
addi t0, a0, 8
vse16.v v10, (t0)
vmax.vv v10, v8, v9
addi t0, a0, 12
vse16.v v10, (t0)
vmax.vx v10, v8, a3
addi t0, a0, 16
vse16.v v10, (t0)
vmaxu.vv v10, v8, v9
addi t0, a0, 20
vse16.v v10, (t0)
vmaxu.vx v10, v8, a3
addi t0, a0, 24
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test
