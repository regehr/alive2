; CHECK: ERROR: an alignment directive inside 'p' asks for 8-byte alignment, but its start is only known to be 4-byte aligned
;
; p is only known to be 4-byte aligned, so the padding the .p2align inside
; it emits depends on where p lands.
define i8 @f() { ret i8 2 }
