; ERROR: unsupported 4-byte symbolic value emitted into section '.rodata'
;
; The real eight-byte load combines a 32-bit relocation and the word 1.
; The lifter used to expand the 32-bit relocation to a full pointer and
; return g. Narrow symbolic values are now rejected; once widths are modeled,
; this should instead produce a counterexample.
@g = external global i8
define ptr @test() { ret ptr @g }
