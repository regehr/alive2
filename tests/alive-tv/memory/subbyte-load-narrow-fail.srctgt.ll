; ERROR: Value mismatch
; store i16 with top 4 bits zero, load i12: LangRef says result = 0x123
define i12 @src(ptr %p) {
  store i16 291, ptr %p
  %v = load i12, ptr %p
  ret i12 %v
}
define i12 @tgt(ptr %p) {
  store i16 291, ptr %p
  ret i12 7
}
