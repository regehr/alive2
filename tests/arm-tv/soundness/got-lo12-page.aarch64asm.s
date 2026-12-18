.text
.globl test
.type test,@function
test:
adrp x0, g
ldr x0, [x0, :got_lo12:g]
ret
.Lfunc_end0:
.size test,.-test
