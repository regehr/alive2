; Source-call equality must compare local argument blocks too.
; ERROR: Value mismatch

define i1 @src(ptr %fp) {
  %p = alloca i8
  store i8 1, ptr %p
  %r1 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  store i8 2, ptr %p
  %r2 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt(ptr %fp) {
  ret i1 true
}
