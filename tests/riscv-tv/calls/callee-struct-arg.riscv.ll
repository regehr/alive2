; ERROR: we don't support structures in arguments yet
declare void @g({i64, i64})
define void @test(i64 %x) {
  %a = insertvalue {i64, i64} poison, i64 %x, 0
  %b = insertvalue {i64, i64} %a, i64 %x, 1
  call void @g({i64, i64} %b)
  ret void
}
