; ERROR: llvm.objc intrinsics not supported
define ptr @f(ptr %p) {
  %r = call ptr @llvm.objc.retain(ptr %p)
  ret ptr %r
}
