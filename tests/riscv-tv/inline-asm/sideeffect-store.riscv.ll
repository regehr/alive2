; no outputs: the asm writes through a pointer it's given in a register
define i64 @f(ptr %p, i64 %v) {
  store i64 1, ptr %p
  call void asm sideeffect "sd $1, 0($0)", "r,r,~{memory}"(ptr %p, i64 %v)
  %r = load i64, ptr %p
  ret i64 %r
}
