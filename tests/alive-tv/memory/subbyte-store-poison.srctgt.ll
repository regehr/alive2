; store poison i12, load i16 -> poison (padding of last byte is poison)
define i16 @src(ptr %p) {
  store i12 poison, ptr %p
  %v = load i16, ptr %p
  ret i16 %v
}
define i16 @tgt(ptr %p) {
  ret i16 poison
}
