; Introducing a store to a byte that might not otherwise be stored to is not
; allowed in general (LangRef, memory model), even if the memory is writable.
@g = global i32 0

define void @src(i1 %c) {
  br i1 %c, label %if, label %exit
if:
  %v = load i32, ptr @g
  %v.inc = add i32 %v, 1
  store i32 %v.inc, ptr @g
  br label %exit
exit:
  ret void
}

define void @tgt(i1 %c) {
  %v = load i32, ptr @g
  %v.inc = add i32 %v, 1
  %new = select i1 %c, i32 %v.inc, i32 %v
  store i32 %new, ptr @g
  ret void
}

; ERROR: Source is more defined than target
