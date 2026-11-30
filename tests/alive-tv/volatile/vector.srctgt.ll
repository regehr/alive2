define <2 x i32> @src(ptr %p, <2 x ptr> %q) {
  store volatile <2 x ptr> %q, ptr %p
  %v = load volatile <2 x i32>, ptr %p
  ret <2 x i32> %v
}

define <2 x i32> @tgt(ptr %p, <2 x ptr> %q) {
  store volatile <2 x ptr> %q, ptr %p
  %v = load volatile <2 x i32>, ptr %p
  ret <2 x i32> %v
}
