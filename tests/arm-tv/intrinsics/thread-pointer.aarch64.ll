; ERROR: llvm.thread intrinsics not supported
define ptr @f() {
  %v = call ptr @llvm.thread.pointer.p0()
  ret ptr %v
}
