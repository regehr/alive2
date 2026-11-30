; Volatile memcpys from/to non-dereferenceable addresses are not UB.
define void @src() {
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr null, i64 4, i1 true)
  ret void
}

define void @tgt() {
  unreachable
}

; ERROR: Source is more defined than target
