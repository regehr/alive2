.text
.file 1 "foo.ll"
.globl test
.type test,@function
test:
mov w0, w1
.loc 1 2 0
b g
.Lfunc_end0:
.size test,.-test
