; The indirect callee may only read its argument @g, so sinking the store to
; @h past the call is fine. Memory outside the arguments must not be compared.

@g = global i8 0
@h = global i8 0

define void @src(ptr %fp) {
  store i8 1, ptr @h
  call void %fp(ptr @g) memory(argmem: read) willreturn nounwind
  ret void
}

define void @tgt(ptr %fp) {
  call void %fp(ptr @g) memory(argmem: read) willreturn nounwind
  store i8 1, ptr @h
  ret void
}
