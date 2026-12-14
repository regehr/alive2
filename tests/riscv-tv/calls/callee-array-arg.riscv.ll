; ERROR: we don't support arrays in arguments yet
declare void @g([2 x i64])
define void @test(i64 %x) {
  %a = insertvalue [2 x i64] poison, i64 %x, 0
  %b = insertvalue [2 x i64] %a, i64 %x, 1
  call void @g([2 x i64] %b)
  ret void
}
