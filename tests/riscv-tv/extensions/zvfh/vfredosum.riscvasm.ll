; vfredosum.vs adds the elements in order, starting from vs1[0]:
; ((2048 + 1) + 1) + 0 + 0 rounds to 2048 at each step (f16 has a spacing
; of 2 there), while adding the two 1s first would give 2050. Alive2
; doesn't model llvm.vector.reduce.fadd, so the inputs are constants
define i16 @f() "target-features"="+zvfh" {
  ret i16 26624
}
