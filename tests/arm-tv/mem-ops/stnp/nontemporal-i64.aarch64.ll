define void @f(ptr %p, i64 %x) {
  store i64 %x, ptr %p, !nontemporal !0
  ret void
}

!0 = !{i32 1}
