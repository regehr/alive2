.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v12, (a2)
vsetivli zero, 2, e16, m1, ta, ma
vluxei16.v v10, (a1), v12
vse16.v v10, (a0)
ret
.Lfunc_end0:
.size test,.-test
