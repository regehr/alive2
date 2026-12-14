.text
.globl test
.type test,@function
test:
vsetvli t0, a1, e32, m2, ta, ma
vrgatherei16.vv v8, v10, v9
ret
.Lfunc_end0:
.size test,.-test
