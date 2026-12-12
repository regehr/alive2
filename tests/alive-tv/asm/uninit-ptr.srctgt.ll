; TEST-ARGS: -tgt-is-asm
; SKIP-IDENTITY
; ERROR: Value mismatch
; CHECK: 3 incorrect transformations

; These functions only access pointer-typed memory. Uninitialized local
; bytes must still hold arbitrary values rather than a null pointer.

define ptr @src1() {
  ret ptr null
}

define ptr @tgt1() {
  %p = alloca ptr, align 8
  %v = load ptr, ptr %p, align 8
  ret ptr %v
}

; Exercise the array representation as well as the single-byte optimization.
define ptr @src2() {
  ret ptr null
}

define ptr @tgt2() {
  %p = alloca [2 x ptr], align 8
  %q = getelementptr [2 x ptr], ptr %p, i64 0, i64 1
  %v = load ptr, ptr %q, align 8
  ret ptr %v
}

; Restarting a lifetime must replace the previous pointer store with
; arbitrary integer bytes, even without explicit integer loads or stores.
define ptr @src3() {
  ret ptr null
}

define ptr @tgt3() {
  %p = alloca ptr, align 8
  call void @llvm.lifetime.start.p0(ptr %p)
  store ptr null, ptr %p, align 8
  call void @llvm.lifetime.end.p0(ptr %p)
  call void @llvm.lifetime.start.p0(ptr %p)
  %v = load ptr, ptr %p, align 8
  ret ptr %v
}

declare void @llvm.lifetime.start.p0(ptr)
declare void @llvm.lifetime.end.p0(ptr)
