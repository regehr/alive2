.text
.globl test
.type test,@function
test:
adrp x8, :got:g
ldr x0, [x8, :lo12:g]
ret
.Lfunc_end0:
.size test,.-test
