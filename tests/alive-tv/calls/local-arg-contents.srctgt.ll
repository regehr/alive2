; The callee may read the contents of a local block passed as argument
declare i8 @h(ptr)

define i8 @src() {
  %a = alloca i8
  store i8 1, ptr %a
  %r = call i8 @h(ptr %a)
  ret i8 %r
}

define i8 @tgt() {
  %a = alloca i8
  store i8 2, ptr %a
  %r = call i8 @h(ptr %a)
  ret i8 %r
}

; ERROR: Source is more defined than target
