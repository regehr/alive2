.option arch, +zvksed
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e32, m1, ta, ma
vsm4r.vv v8, v9
ret
.Lfunc_end0:
.size test,.-test
