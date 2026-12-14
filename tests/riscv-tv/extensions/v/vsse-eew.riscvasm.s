.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e8, m1, ta, ma
vle8.v v8, (a1)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v9, (a1)
vsetivli zero, 2, e64, m1, ta, ma
vle64.v v10, (a1)
vsetivli zero, 2, e8, m1, ta, ma
li t0, 3
vsse8.v v8, (a0), t0
vsetivli zero, 2, e16, m1, ta, ma
li t0, -2
vsse16.v v9, (a2), t0
vsetivli zero, 2, e64, m1, ta, ma
li t0, 16
vsse64.v v10, (a3), t0
ret
.Lfunc_end0:
.size test,.-test
