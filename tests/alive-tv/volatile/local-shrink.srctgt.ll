; Volatile accesses to a local don't prevent shrinking it (e.g., SROA)

define void @src(i32 %x) {
  %a = alloca i64
  store volatile i32 %x, ptr %a
  ret void
}
define void @tgt(i32 %x) {
  %a = alloca i32
  store volatile i32 %x, ptr %a
  ret void
}
