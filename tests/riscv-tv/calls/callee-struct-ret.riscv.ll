; ERROR: we don't support structures in return values yet
declare {i64, i64} @g()
define i64 @test() {
  %s = call {i64, i64} @g()
  %r = extractvalue {i64, i64} %s, 0
  ret i64 %r
}
