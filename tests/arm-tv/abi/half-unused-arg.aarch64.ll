; no instruction uses %x, but its type still has to be checked: this used
; to reach an assertion in getBitWidth()

define i32 @f(i32 %a, half %x) {
  ret i32 %a
}
