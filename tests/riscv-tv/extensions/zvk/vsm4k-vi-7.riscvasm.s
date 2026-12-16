.option arch, +zvksed
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e32, m1, ta, ma
vsm4k.vi v8, v9, 7
ret
.Lfunc_end0:
.size test,.-test
