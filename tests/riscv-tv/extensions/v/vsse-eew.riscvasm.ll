; strided stores of 8-, 16-, and 64-bit elements; element i goes to
; base + i * stride, and the stride can be negative
define void @test(ptr %d8, ptr %src, ptr %d16, ptr %d64) {
  %b0 = load i8, ptr %src, align 1
  %s1 = getelementptr i8, ptr %src, i64 1
  %b1 = load i8, ptr %s1, align 1
  %h0 = load i16, ptr %src, align 2
  %s2 = getelementptr i8, ptr %src, i64 2
  %h1 = load i16, ptr %s2, align 2
  %w0 = load i64, ptr %src, align 8
  %s8 = getelementptr i8, ptr %src, i64 8
  %w1 = load i64, ptr %s8, align 8
  store i8 %b0, ptr %d8, align 1
  %q8 = getelementptr i8, ptr %d8, i64 3
  store i8 %b1, ptr %q8, align 1
  store i16 %h0, ptr %d16, align 2
  %q16 = getelementptr i8, ptr %d16, i64 -2
  store i16 %h1, ptr %q16, align 2
  store i64 %w0, ptr %d64, align 8
  %q64 = getelementptr i8, ptr %d64, i64 16
  store i64 %w1, ptr %q64, align 8
  ret void
}
