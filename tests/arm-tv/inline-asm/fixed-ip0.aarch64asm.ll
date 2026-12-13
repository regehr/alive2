; ip0 is x16. llc doesn't know this name, so the target is given as assembly
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, #1", "=r,{ip0}"(i64 %a)
  ret i64 %r
}
