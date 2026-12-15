; CHECK: 1 correct transformations
;
; @big is emitted as a 400000000-byte .zero in .bss and @c as a .comm of
; the same size. The lifter used to keep them one byte at a time and ran
; out of memory.
@big = global [100000000 x i32] zeroinitializer, align 16
@c = common global [400000000 x i8] zeroinitializer, align 16

define i32 @test(i64 %i) {
  %p = getelementptr [100000000 x i32], ptr @big, i64 0, i64 %i
  %v = load i32, ptr %p, align 4
  %q = getelementptr [400000000 x i8], ptr @c, i64 0, i64 %i
  %w = load i8, ptr %q, align 1
  %x = zext i8 %w to i32
  %r = add i32 %v, %x
  ret i32 %r
}
