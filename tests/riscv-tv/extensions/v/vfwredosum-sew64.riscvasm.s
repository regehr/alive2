.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e64, m1, ta, ma
vfwredosum.vs v8, v8, v9
ret
.size test,.-test
