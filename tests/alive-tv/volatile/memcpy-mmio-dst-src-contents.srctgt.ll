; The bytes read by a volatile memcpy are observable even when they aren't
; written to memory, so the source buffer's contents can't change.
; null stands in for an MMIO address: it's known not to be dereferenceable.
; (With a plain pointer argument, the counterexample would only be the case
; where it is dereferenceable and the bytes land in memory.)
define void @src() {
  %buf = alloca i32
  store i32 1, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 4, i1 true)
  ret void
}

define void @tgt() {
  %buf = alloca i32
  store i32 2, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 4, i1 true)
  ret void
}

; ERROR: Source is more defined than target
