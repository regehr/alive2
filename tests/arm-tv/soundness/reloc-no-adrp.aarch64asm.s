.text
.globl test
.type test,@function
test:
add x0, x0, :lo12:g
ret
.Lfunc_end0:
.size test,.-test
