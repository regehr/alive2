; CHECK: 1 incorrect
; the asm calls g with SP only 8-byte aligned

declare void @g()
define void @f() {
  call void @g()
  ret void
}
