; Dropping memory(none) must not compare the source's discarded snapshot
; against the target's post-store memory.

@g = global i8 0

define i8 @src(ptr %fp) {
  store i8 1, ptr @g
  %r = call i8 %fp() memory(none) willreturn nounwind
  ret i8 %r
}

define i8 @tgt(ptr %fp) {
  store i8 1, ptr @g
  %r = call i8 %fp() memory(read) willreturn nounwind
  ret i8 %r
}
