.text
.globl test
.type test,@function
test:
vsetivli zero, 1, e32, m1, ta, ma
vle32.v v12, (a2)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vwredsum.vs v10, v8, v12
vsetivli zero, 1, e32, m1, ta, ma
vse32.v v10, (a0)
ret
.Lfunc_end0:
.size test,.-test
