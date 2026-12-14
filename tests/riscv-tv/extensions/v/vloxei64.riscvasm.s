.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e64, m1, ta, ma
vle64.v v12, (a2)
vsetivli zero, 2, e16, m1, ta, ma
vloxei64.v v10, (a1), v12
vse16.v v10, (a0)
ret
.Lfunc_end0:
.size test,.-test
