; an i operand can be a symbol; ${0:c} prints it bare, here in a comment
@g = global i32 0

define i64 @f(i64 %a) {
  call void asm sideeffect "# ${0:c}", "i"(ptr @g)
  %r = add i64 %a, 1
  ret i64 %r
}
