; The bcmp result is nonzero (a precondition on its nondet var), so the source
; always returns the frozen value, never undef.
; ERROR: Target's return value is more undefined

declare i32 @bcmp(ptr, ptr, i64)

define i8 @src() {
  %a = alloca i8
  %b = alloca i8
  store i8 1, ptr %a
  store i8 2, ptr %b
  %c = call i32 @bcmp(ptr %a, ptr %b, i64 1)
  %nz = icmp ne i32 %c, 0
  %x = freeze i8 poison
  %r = select i1 %nz, i8 %x, i8 undef
  ret i8 %r
}

define i8 @tgt() {
  ret i8 undef
}
