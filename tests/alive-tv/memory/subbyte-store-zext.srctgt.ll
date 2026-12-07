; store i12, load i16: result is the zero-extended value
; (old semantics: the i16 load was poison)
define i16 @src(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  %z = zext i12 %x to i16
  ret i16 %z
}

define i16 @tgt(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  %v = load i16, ptr %p
  ret i16 %v
}
