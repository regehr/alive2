.option arch, +zvknhb
.text
.globl test
.type test,@function
test:
vsetivli zero, 4, e64, m2, ta, ma
vsha2ch.vv v8, v10, v12
ret
.Lfunc_end0:
.size test,.-test
