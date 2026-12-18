; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; g is only 4-byte aligned, so g+4 can carry out of the low 12 bits, and then
; %hi(g) and %lo(g+4) don't go together. With g at 0x137fc, this loads from
; 0x12800 rather than 0x13800. The lifter checks that %hi and %lo name the
; same symbol but ignores their offsets.
@g = external global [2 x i32], align 4
define i32 @test() {
  %v = load i32, ptr getelementptr (i8, ptr @g, i64 4)
  ret i32 %v
}
