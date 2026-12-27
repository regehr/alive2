; CHECK: 1 incorrect transformations

; memcpy takes a 64-bit length, so an i32 length has to be zero-extended. the
; asm leaves a 1 in the upper half of the register
define void @f(ptr %d, ptr %s) {
  call void @llvm.memcpy.p0.p0.i32(ptr %d, ptr %s, i32 1000, i1 false)
  ret void
}

declare void @llvm.memcpy.p0.p0.i32(ptr, ptr, i32, i1)
