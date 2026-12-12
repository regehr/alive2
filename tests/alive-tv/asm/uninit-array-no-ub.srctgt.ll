; TEST-ARGS: -tgt-is-asm -disallow-ub-exploitation

; The initial array remains registered as nondeterministic even after a
; single-byte allocation and a full store have replaced its contents.

define i8 @src() null_pointer_is_valid {
  ret i8 7
}

define i8 @tgt() null_pointer_is_valid {
  %p = alloca i8
  store i8 7, ptr %p
  %v = load i8, ptr %p
  ret i8 %v
}
