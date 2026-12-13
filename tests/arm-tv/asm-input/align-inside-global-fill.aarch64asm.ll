; CHECK: 1 correct transformations
;
; The .p2align inside p pads it with its fill value, 0xaa.
define i8 @f() { ret i8 170 }
