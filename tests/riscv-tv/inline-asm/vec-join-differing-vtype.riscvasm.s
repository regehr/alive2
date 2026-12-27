.text
.globl f
.type f,@function
f:
beqz a1, .LBB0_2
li a0, 4294967297
ret
.LBB0_2:
li a0, 281479271743489
ret
.Lfunc_end0:
.size f,.-f
