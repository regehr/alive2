.text
.globl test
.type test,@function
test:
lui a0, %tprel_hi(x)
ret
.Lfunc_end0:
.size test,.-test
