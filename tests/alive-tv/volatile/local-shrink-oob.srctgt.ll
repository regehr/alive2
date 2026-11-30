define i32 @src(i32 %x) {
  %a = alloca i64
  %g = getelementptr i8, ptr %a, i64 4
  store volatile i32 %x, ptr %g
  %v = load volatile i32, ptr %g
  ret i32 %v
}
define i32 @tgt(i32 %x) {
  %a = alloca i32
  %g = getelementptr i8, ptr %a, i64 4
  store volatile i32 %x, ptr %g
  %v = load volatile i32, ptr %g
  ret i32 %v
}

; ERROR: Source is more defined than target
