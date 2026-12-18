; CHECK: 1 incorrect transformations
;
; Nothing puts the page of g in x0.
@g = external global i64
define ptr @test() {
  ret ptr @g
}
