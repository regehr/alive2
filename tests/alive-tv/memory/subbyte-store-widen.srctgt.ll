; replace i12 store with zext + i16 store: valid under LangRef
define i12 @src(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  %v = load i12, ptr %p
  ret i12 %v
}
define i12 @tgt(ptr %p, i12 %x) {
  %z = zext i12 %x to i16
  store i16 %z, ptr %p
  %v = load i12, ptr %p
  ret i12 %v
}
