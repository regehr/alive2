.text
.globl test
.type test,@function
test:
vsetivli zero, 8, e8, mf2, ta, ma
vfadd.vv v8, v8, v9
ret
.size test,.-test
