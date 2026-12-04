; The indirect callee reads @g, which holds 1 in src and 2 in tgt, so the
; calls may return different values. This used to verify because memory was
; not compared when matching indirect calls.
; ERROR: Source is more defined than target

@g = global i8 0

define i8 @src(ptr %fp) {
  store i8 1, ptr @g
  %r = call i8 %fp(ptr @g) memory(argmem: read) willreturn nounwind
  ret i8 %r
}

define i8 @tgt(ptr %fp) {
  store i8 2, ptr @g
  %r = call i8 %fp(ptr @g) memory(argmem: read) willreturn nounwind
  store i8 1, ptr @g
  ret i8 %r
}
