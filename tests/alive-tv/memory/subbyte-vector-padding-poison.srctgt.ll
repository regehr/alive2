; vector: padding bad -> only lane in last byte poison
; (old semantics: the whole <3 x i4> load was poison)
define <3 x i4> @src(ptr %p) {
  store i16 61731, ptr %p
  ret <3 x i4> <i4 3, i4 2, i4 poison>
}

define <3 x i4> @tgt(ptr %p) {
  store i16 61731, ptr %p
  %v = load <3 x i4>, ptr %p
  ret <3 x i4> %v
}
