; ERROR: Target is more poisonous than source
; should fail: lane 1 is not poison
define <3 x i4> @src(ptr %p) {
  store i16 61731, ptr %p
  %v = load <3 x i4>, ptr %p
  ret <3 x i4> %v
}
define <3 x i4> @tgt(ptr %p) {
  store i16 61731, ptr %p
  ret <3 x i4> <i4 3, i4 poison, i4 poison>
}
