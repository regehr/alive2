; Two calls to the same function, which reads @g, with @g holding different
; values, need not return the same result. This used to verify because memory
; was not compared when relating two indirect calls in src.
; ERROR: Value mismatch

@g = global i8 0

define i1 @src(ptr %fp) {
  store i8 1, ptr @g
  %r1 = call i8 %fp(ptr @g) memory(argmem: read) willreturn nounwind
  store i8 2, ptr @g
  %r2 = call i8 %fp(ptr @g) memory(argmem: read) willreturn nounwind
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt(ptr %fp) {
  store i8 2, ptr @g
  ret i1 true
}
