; ERROR: Mismatch in memory
; final memory: tgt must zero padding (store i16 garbage instead of i12)
define void @src(ptr %p, i12 %x) {
  store i12 %x, ptr %p
  ret void
}
define void @tgt(ptr %p, i12 %x) {
  %z = sext i12 %x to i16
  store i16 %z, ptr %p
  ret void
}
