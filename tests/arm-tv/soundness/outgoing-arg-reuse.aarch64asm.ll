; CHECK: 1 incorrect transformations
;
; The ninth argument's stack slot belongs to the callee, which may overwrite
; it, so it can't be reloaded after the call to recover x
declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, i64)
define i64 @test(i64 %x) {
  call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 %x)
  ret i64 %x
}
