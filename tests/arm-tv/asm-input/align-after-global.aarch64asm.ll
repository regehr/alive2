; CHECK: 1 correct transformations
;
; The .p2align after p's data, which has no .size, pads before q rather
; than inside p, and doesn't move p's bytes.
define i8 @f() { ret i8 2 }
