; A symbolic non-poison condition is insufficient to restrict readable memory
; to @h: when %use_h is false, the poison argument may refer to @g.
; ERROR: Value mismatch

@g = global i8 0
@h = global i8 0

define i1 @src(ptr %fp, i1 noundef %use_h) {
  %p = select i1 %use_h, ptr @h, ptr poison
  store i8 1, ptr @g
  %r1 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  store i8 2, ptr @g
  %r2 = call i8 %fp(ptr %p) memory(argmem: read) willreturn nounwind
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt(ptr %fp, i1 noundef %use_h) {
  store i8 2, ptr @g
  ret i1 true
}
