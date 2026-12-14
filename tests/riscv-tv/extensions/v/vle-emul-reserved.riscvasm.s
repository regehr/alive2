.text
.globl test
.type test,@function
test:
vsetvli t0, a1, e8, m8, ta, ma
vle64.v v8, (a0)
ret
.Lfunc_end0:
.size test,.-test
