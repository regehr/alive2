; load i12 is poison iff the padding bits are nonzero; otherwise it is
; the truncation of the i16 at the same address
; (old semantics: an i12 load from memory not written as i12 was poison,
; and vice versa, so tgt is more poisonous than src)
define i12 @src(ptr %p) {
  %v = load i12, ptr %p
  ret i12 %v
}

define i12 @tgt(ptr %p) {
  %w = load i16, ptr %p
  %hi = lshr i16 %w, 12
  %ok = icmp eq i16 %hi, 0
  %t = trunc i16 %w to i12
  %r = select i1 %ok, i12 %t, i12 poison
  ret i12 %r
}
