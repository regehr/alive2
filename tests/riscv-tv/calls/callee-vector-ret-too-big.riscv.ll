; ERROR: Unsupported Function Return: a callee's vector return value would be returned at UNSUPPORTED
declare <64 x i64> @g()
define void @test(ptr %p) {
  %v = call <64 x i64> @g()
  store <64 x i64> %v, ptr %p
  ret void
}
