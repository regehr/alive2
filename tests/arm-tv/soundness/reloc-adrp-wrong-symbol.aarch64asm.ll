; CHECK: 1 incorrect transformations
;
; This combines the page of h with the page offset of g.
@g = external global i32
@h = external global i32
define i32 @test() {
  %v = load i32, ptr @g
  %w = load i32, ptr @h
  %z = and i32 %w, 0
  %r = or i32 %v, %z
  ret i32 %r
}
