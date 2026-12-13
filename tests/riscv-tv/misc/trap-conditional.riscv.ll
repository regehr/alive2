define i64 @f(i64 %a) {
  %c = icmp ugt i64 %a, 10
  br i1 %c, label %t, label %r
t:
  call void @llvm.trap()
  unreachable
r:
  ret i64 %a
}
