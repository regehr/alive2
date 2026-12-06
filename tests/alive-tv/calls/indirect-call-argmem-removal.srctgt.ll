; Weakening the target's attributes does not invalidate the source's promise
; that the callee can only read @g.

@g = global i8 0
@h = global i8 0

define i8 @src(ptr %fp) {
  store i8 1, ptr @h
  %r = call i8 %fp(ptr @g) memory(argmem: read) willreturn nounwind
  ret i8 %r
}

define i8 @tgt(ptr %fp) {
  %r = call i8 %fp(ptr @g) memory(read) willreturn nounwind
  store i8 1, ptr @h
  ret i8 %r
}
