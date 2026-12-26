define void @f(ptr %p, <4 x i32> %x) {
  store <4 x i32> %x, ptr %p, !nontemporal !0
  ret void
}

!0 = !{i32 1}
