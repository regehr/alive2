; The length is smaller than the pattern; offsets must still fit the pattern size

declare void @memset_pattern8(ptr, ptr, i64)
declare void @memset_pattern16(ptr, ptr, i64)

define void @src(ptr %p, ptr %q) {
  call void @memset_pattern16(ptr %p, ptr %q, i64 5)
  ret void
}

define void @tgt(ptr %p, ptr %q) {
  call void @memset_pattern8(ptr %p, ptr %q, i64 5)
  ret void
}
