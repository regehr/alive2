; an over-aligned alloca makes the prologue realign SP, which adds up to
; MaxAlign bytes to the recorded frame size. the address doesn't escape,
; because passing it on gives a false alarm (GAPS.md)
declare void @g(i64)
define void @f() {
  %p = alloca i32, align 64
  %i = ptrtoint ptr %p to i64
  %m = and i64 %i, 63
  call void @g(i64 %m)
  ret void
}
