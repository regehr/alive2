; fadd.h, fsub.h, and fmul.h
define void @test(ptr %p, half %a, half %b) {
  %t0 = fadd half %a, %b
  %t1 = fsub half %a, %b
  %t2 = fmul half %a, %b
  store half %t0, ptr %p, align 2
  %p1 = getelementptr i8, ptr %p, i64 2
  store half %t1, ptr %p1, align 2
  %p2 = getelementptr i8, ptr %p, i64 4
  store half %t2, ptr %p2, align 2
  ret void
}
