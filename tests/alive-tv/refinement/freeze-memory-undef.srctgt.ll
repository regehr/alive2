; Memory refinement doesn't check undefinedness yet: a stored frozen value
; may not be replaced by undef (loading it back would expose the difference).
; XFAIL: Transformation seems to be correct!
; ERROR: Mismatch in memory

define void @src(ptr %p) {
  %x = freeze i8 poison
  store i8 %x, ptr %p
  ret void
}

define void @tgt(ptr %p) {
  store i8 undef, ptr %p
  ret void
}
