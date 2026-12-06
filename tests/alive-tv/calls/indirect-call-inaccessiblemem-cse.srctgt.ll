; Accessible stores cannot change the results of these calls.

@h = global i8 0

define i1 @src(ptr %fp) {
  store i8 1, ptr @h
  %r1 = call i8 %fp() memory(inaccessiblemem: read) willreturn nounwind
  store i8 2, ptr @h
  %r2 = call i8 %fp() memory(inaccessiblemem: read) willreturn nounwind
  %c = icmp eq i8 %r1, %r2
  ret i1 %c
}

define i1 @tgt(ptr %fp) {
  store i8 2, ptr @h
  ret i1 true
}
