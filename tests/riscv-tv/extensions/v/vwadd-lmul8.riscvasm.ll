; ERROR: widening or narrowing instruction with LMUL = 8, which is reserved
define void @test(ptr %p, i64 %n) {
  ret void
}
