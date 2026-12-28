; FALSE ALARM on master: @f can't read @g, so the store can move across the call.
; Alive2 says "Source is more defined than target".

@g = global i8 0

declare void @f() memory(argmem: read, inaccessiblemem: read) nounwind willreturn

define void @src() {
  store i8 1, ptr @g
  call void @f()
  ret void
}

define void @tgt() {
  call void @f()
  store i8 1, ptr @g
  ret void
}
