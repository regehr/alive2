; ERROR: vector register read with two different EEWs, which is reserved
define void @test(ptr %p, i64 %n) {
  ret void
}
