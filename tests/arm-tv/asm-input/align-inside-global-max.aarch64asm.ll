; CHECK: 1 correct transformations
;
; Reaching 8-byte alignment would take 7 bytes of padding, more than the
; .p2align's limit of 2, so it emits none and the 2 is at p+1.
define i8 @f() { ret i8 2 }
