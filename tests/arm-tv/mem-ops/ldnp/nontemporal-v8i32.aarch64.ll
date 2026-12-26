define void @f(ptr %p, ptr %q) {
  %x = load <8 x i32>, ptr %p, !nontemporal !0
  store <8 x i32> %x, ptr %q
  ret void
}

!0 = !{i32 1}
