; The argument may alias @h, so the store can change the call's result.
; ERROR: Value mismatch

@h = global i8 0

define i1 @src(ptr %fp, ptr %p) {
  store i8 1, ptr @h
  %r1 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  store i8 2, ptr @h
  %r2 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt(ptr %fp, ptr %p) {
  store i8 2, ptr @h
  ret i1 true
}
