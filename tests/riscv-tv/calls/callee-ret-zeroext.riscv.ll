; zeroext on the call site, and on the declaration
declare zeroext i8 @g()
declare i8 @h()
define i64 @test() {
  %a = call i8 @g()
  %b = call zeroext i8 @h()
  %x = zext i8 %a to i64
  %y = zext i8 %b to i64
  %r = add i64 %x, %y
  ret i64 %r
}
