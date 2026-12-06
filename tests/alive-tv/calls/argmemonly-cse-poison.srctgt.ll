; A poison argument may refer to @g, so these calls need not return the same
; value even though both arguments have the same dummy pointer payload.
; ERROR: Value mismatch

@g = global i8 0

declare i8 @f(ptr) memory(argmem: read) willreturn nounwind

define i1 @src() {
  store i8 1, ptr @g
  %r1 = call i8 @f(ptr poison)
  store i8 2, ptr @g
  %r2 = call i8 @f(ptr poison)
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt() {
  store i8 2, ptr @g
  ret i1 true
}
