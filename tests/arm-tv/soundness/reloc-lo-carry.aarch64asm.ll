; CHECK: 1 incorrect transformations
;
; g is only 4-byte aligned, so g+4 can be on the page after g's, and then the
; adrp of g and :lo12:g+4 don't go together.
@g = external global [2 x i32], align 4
define i32 @test() {
  %v = load i32, ptr getelementptr (i8, ptr @g, i64 4)
  ret i32 %v
}
