.text
.globl test
.type test,@function
test:
li a0, 16
vsetvli a1, zero, e32, m2, ta, ma
vnsrl.wx v12, v8, a0
vnsrl.wi v14, v8, 0
vadd.vv v8, v14, v12
ret
.Lfunc_end0:
.size test,.-test
