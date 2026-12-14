.text
.globl test
.type test,@function
test:
vsetvli t0, a1, e64, m1, ta, ma
vwredsum.vs v8, v9, v10
ret
.Lfunc_end0:
.size test,.-test
