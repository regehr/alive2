; ERROR: Source and target don't have the same return domain

declare void @g(i1) willreturn
declare void @h() noreturn

define void @src() {
  %x = freeze i1 poison
  call void @g(i1 %x)
  br i1 %x, label %noreturn, label %return

noreturn:
  call void @h()
  unreachable

return:
  ret void
}

define void @tgt() {
  call void @g(i1 false)
  call void @h()
  unreachable
}
