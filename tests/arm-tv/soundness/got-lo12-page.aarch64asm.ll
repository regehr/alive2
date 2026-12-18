; CHECK: 1 incorrect transformations
;
; This combines the page of g with the page offset of g's GOT entry.
@g = external global i64
define ptr @test() {
  ret ptr @g
}
