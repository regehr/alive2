; ld2 to lane 0, post-indexed by a register; the second register is
; stored through the updated base. the asm also reads the bytes before %q
define void @f(<2 x i64> %a, <2 x i64> %b, ptr dereferenceable(16) %p, i64 %n) {
  %q = getelementptr i8, ptr %p, i64 8
  %y = load i64, ptr %q
  %b2 = insertelement <2 x i64> %b, i64 %y, i64 0
  %pn = getelementptr i8, ptr %p, i64 %n
  store <2 x i64> %b2, ptr %pn, align 1
  ret void
}
