; top bits nonzero -> poison
define i12 @src(ptr %p) {
  store i16 61731, ptr %p
  %v = load i12, ptr %p
  ret i12 %v
}
define i12 @tgt(ptr %p) {
  store i16 61731, ptr %p
  ret i12 poison
}
