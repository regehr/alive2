.option arch, +zvksh
.text
.globl test
.type test,@function
test:
vsetivli zero, 8, e32, m2, ta, ma
vsm3c.vi v8, v10, 31
ret
.Lfunc_end0:
.size test,.-test
