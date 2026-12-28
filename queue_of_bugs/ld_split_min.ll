define i64 @src(ptr %s) {
  %r = load i64, ptr %s, align 1
  ret i64 %r
}

define i64 @tgt(ptr %s) {
  %q = load ptr, ptr %s, align 1
  %r = ptrtoint ptr %q to i64
  ret i64 %r
}
