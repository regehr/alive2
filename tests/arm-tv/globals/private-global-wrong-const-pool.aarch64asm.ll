; CHECK: 1 incorrect transformations

; the assembly loads from .LCPI0_0, a constant pool entry, not from @.LCPI0_0,
; whose symbol is .L.LCPI0_0. these used to be taken for the same global

@.LCPI0_0 = private constant i32 9

define i32 @f() {
  %x = load i32, ptr @.LCPI0_0
  ret i32 %x
}
