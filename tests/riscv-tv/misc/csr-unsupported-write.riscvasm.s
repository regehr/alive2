.text
.globl test
.type test,@function
test:
csrwi frm, 0
ret
.Lfunc_end0:
.size test,.-test
