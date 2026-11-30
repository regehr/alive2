define i64 @src(ptr %p) {
  %a = load volatile i32, ptr %p
  %q = getelementptr i8, ptr %p, i64 4
  %b = load volatile i32, ptr %q
  %a64 = zext i32 %a to i64
  %b64 = zext i32 %b to i64
  %hi = shl i64 %b64, 32
  %r = or i64 %hi, %a64
  ret i64 %r
}

define i64 @tgt(ptr %p) {
  %r = load volatile i64, ptr %p
  ret i64 %r
}

; ERROR: Source is more defined than target
