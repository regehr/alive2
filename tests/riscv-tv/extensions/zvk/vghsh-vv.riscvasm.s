.option arch, +zvkg
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e32, m1, ta, ma
vghsh.vv v8, v9, v10
ret
.Lfunc_end0:
.size test,.-test
