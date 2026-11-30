; Volatile accesses to a local don't prevent splitting and rebasing it (e.g., SROA)

define i8 @src() {
  %a = alloca [2500 x i64]
  %g = getelementptr i8, ptr %a, i64 552
  %v = load volatile i8, ptr %g
  store volatile i8 %v, ptr %g
  ret i8 %v
}
define i8 @tgt() {
  %a = alloca i64
  %v = load volatile i8, ptr %a
  store volatile i8 %v, ptr %a
  ret i8 %v
}
