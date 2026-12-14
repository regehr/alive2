; ERROR: we don't support arrays in return values yet
declare [2 x i64] @g()
define i64 @test() {
  %s = call [2 x i64] @g()
  %r = extractvalue [2 x i64] %s, 0
  ret i64 %r
}
