; asm goto: the asm branches to the indirect destination when a is zero
define i32 @f(i64 %a) {
  callbr void asm "beqz $0, ${1:l}", "r,!i"(i64 %a) to label %fall [label %taken]
fall:
  ret i32 0
taken:
  ret i32 1
}
