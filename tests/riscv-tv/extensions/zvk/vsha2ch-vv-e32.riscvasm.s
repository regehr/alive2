.option arch, +zvknhb
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e32, m1, ta, ma
vsha2ch.vv v8, v9, v10
ret
.Lfunc_end0:
.size test,.-test
