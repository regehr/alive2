; CHECK: 1 incorrect transformations
;
; This combines the page of g's GOT entry with the page offset of g itself.
@g = external global i64
define i64 @test() {
  %v = load i64, ptr @g
  ret i64 %v
}
