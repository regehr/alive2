.option arch, +zvkned
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e32, m1, ta, ma
vaeskf2.vi v8, v9, 2
ret
.Lfunc_end0:
.size test,.-test
