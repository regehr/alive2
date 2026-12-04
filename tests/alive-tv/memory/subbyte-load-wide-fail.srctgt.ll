; ERROR: Value mismatch
; store i12, load i16: LangRef says zext
define i16 @src(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  %v = load i16, ptr %p
  ret i16 %v
}
define i16 @tgt(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  ret i16 12345
}
