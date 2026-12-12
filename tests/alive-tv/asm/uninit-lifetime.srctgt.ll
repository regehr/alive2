; TEST-ARGS: -tgt-is-asm
; SKIP-IDENTITY
; ERROR: Value mismatch

; lifetime.start makes the slot's contents arbitrary again, even after a
; store of 0.

define i64 @src() {
  ret i64 0
}

define i64 @tgt() {
  %p = alloca i64
  call void @llvm.lifetime.start.p0(ptr %p)
  store i64 0, ptr %p
  call void @llvm.lifetime.end.p0(ptr %p)
  call void @llvm.lifetime.start.p0(ptr %p)
  %v = load i64, ptr %p
  ret i64 %v
}

declare void @llvm.lifetime.start.p0(ptr)
declare void @llvm.lifetime.end.p0(ptr)
