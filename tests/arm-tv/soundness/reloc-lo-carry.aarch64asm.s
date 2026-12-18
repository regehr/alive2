.text
.globl test
.type test,@function
test:
adrp x8, g
ldr w0, [x8, :lo12:g+4]
ret
.Lfunc_end0:
.size test,.-test
