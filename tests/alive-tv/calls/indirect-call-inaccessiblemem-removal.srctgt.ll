; Use the source's inaccessible memory block even when the target's
; attributes no longer identify an inaccessible-memory-only call.

@h = global i8 0

define i8 @src(ptr %fp) {
  store i8 1, ptr @h
  %r = call i8 %fp() memory(inaccessiblemem: read) willreturn nounwind
  ret i8 %r
}

define i8 @tgt(ptr %fp) {
  %r = call i8 %fp() memory(read) willreturn nounwind
  store i8 1, ptr @h
  ret i8 %r
}
