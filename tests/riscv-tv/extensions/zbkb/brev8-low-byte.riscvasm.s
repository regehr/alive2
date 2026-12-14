.option arch, +zbkb
.text
.globl f
.type f,@function
f:
brev8 a0, a0
andi a0, a0, 255
ret
.Lfunc_end0:
.size f,.-f
