; ERROR: llvm.ubsantrap not supported

define void @f(i1 %c) {
  br i1 %c, label %t, label %e
t:
  call void @llvm.ubsantrap(i8 7)
  unreachable
e:
  ret void
}
