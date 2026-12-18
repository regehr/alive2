; CHECK: 1 incorrect transformations
;
; %hi(g+8192) and %lo(g) give g+8192, whatever g's alignment is
@g = external global [4 x i32], align 16
define i32 @test() {
  %v = load i32, ptr @g
  ret i32 %v
}
