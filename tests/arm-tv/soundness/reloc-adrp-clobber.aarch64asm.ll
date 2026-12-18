; CHECK: 1 incorrect transformations
;
; x8 is caller-saved, so it doesn't hold the page of g after the call.
@g = external global i64
declare void @h()
define i64 @test() {
  call void @h()
  %v = load i64, ptr @g
  ret i64 %v
}
