; code that doesn't depend on vscale is only checked once
; CHECK: 1 correct transformations
; CHECK-NOT: vscale =
declare void @g()
define i64 @test(i64 %a, i64 %b) {
  call void @g()
  %r = add i64 %a, %b
  ret i64 %r
}
