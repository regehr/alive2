; The indirect callee may only read inaccessible memory, so sinking the store
; to @h past the call is fine. Accessible memory must not be compared.

@h = global i8 0

define void @src(ptr %fp) {
  store i8 1, ptr @h
  call void %fp() memory(inaccessiblemem: read) willreturn nounwind
  ret void
}

define void @tgt(ptr %fp) {
  call void %fp() memory(inaccessiblemem: read) willreturn nounwind
  store i8 1, ptr @h
  ret void
}
