.text
.globl test
.type test,@function
test:
adrp x8, :got:g
str x0, [x8, :got_lo12:g]
ret
.Lfunc_end0:
.size test,.-test
