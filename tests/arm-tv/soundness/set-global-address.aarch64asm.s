.text
.globl test
.type test,@function
test:
adrp x0, g
add x0, x0, :lo12:g
ret
.Lfunc_end0:
.size test,.-test
.set g, h+4
