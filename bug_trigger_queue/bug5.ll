define void @src(ptr writeonly dereferenceable(8) %a) {
  %pp = alloca ptr
  store ptr %a, ptr %pp
  %p = load ptr, ptr %pp, !dereferenceable !{i64 4}
  store i64 0, ptr %a
  ret void
}
define void @tgt(ptr writeonly dereferenceable(8) %a) {
  store i64 1, ptr %a
  ret void
}
