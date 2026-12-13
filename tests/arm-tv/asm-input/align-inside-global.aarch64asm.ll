; CHECK: 1 correct transformations
;
; The .p2align inside p pads it with zeros up to offset 8, so the 2 is at
; p+8, not p+1.
define i8 @f() { ret i8 2 }
