; @g may read the store to %a, so it can't be sunk below the call
; ERROR: Source is more defined than target

define i8 @f() {
  %a = alloca i8
  store i8 3, ptr %a
  %b = call i8 @g(ptr %a)
  ret i8 %b
}

declare i8 @g(ptr)
