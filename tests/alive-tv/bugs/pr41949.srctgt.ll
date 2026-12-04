; https://bugs.llvm.org/show_bug.cgi?id=41949 with minor fixes
; The i12 store zero-extends to i16 and is stored big-endian, so the
; load reads 0x0014ffff, not 0x014fffff.
; ERROR: Value mismatch
target datalayout = "E"

define i32 @src(ptr %p) {
  %u = alloca i32
  store i32 -1, ptr %u
  store i12 20, ptr %u
  %v = load i32, ptr %u
  ret i32 %v
}

define i32 @tgt(ptr %p) {
  %u = alloca i32
  store i32 22020095, ptr %u
  %v = load i32, ptr %u
  ret i32 %v
}
