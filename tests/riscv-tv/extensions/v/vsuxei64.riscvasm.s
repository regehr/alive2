.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e64, m1, ta, ma
vle64.v v12, (a2)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vsuxei64.v v8, (a0), v12
ret
.Lfunc_end0:
.size test,.-test
