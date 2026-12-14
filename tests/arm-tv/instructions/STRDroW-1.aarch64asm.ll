; str of a D register, at a sign-extended, scaled W register offset
define void @f(ptr %p, i32 %i, double %x) {
  %j = sext i32 %i to i64
  %a = getelementptr double, ptr %p, i64 %j
  store double %x, ptr %a, align 1
  ret void
}
