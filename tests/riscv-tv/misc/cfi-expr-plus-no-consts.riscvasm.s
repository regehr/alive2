.text
.globl test
.type test,@function
test:
.cfi_startproc
.cfi_escape 0x0f, 0x05, 0x72, 0x00, 0x11, 0x20, 0x22
ret
.cfi_endproc
.Lfunc_end0:
.size test,.-test
