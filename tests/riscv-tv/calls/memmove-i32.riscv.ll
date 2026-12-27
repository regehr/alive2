; the asm calls memmove, whose length is an i64. the lifter models that as the
; i64 overload of the intrinsic, which this module doesn't declare
define void @f(ptr %d, ptr %s) {
  call void @llvm.memmove.p0.p0.i32(ptr %d, ptr %s, i32 1000, i1 false)
  ret void
}

declare void @llvm.memmove.p0.p0.i32(ptr, ptr, i32, i1)
