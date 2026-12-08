; The initializer of a constant global passed byval must be kept: the
; callee receives a copy of its contents.

@a = constant i32 1
@b = constant i32 2

declare i32 @g(ptr byval(i32))

define i32 @src() {
  %r = call i32 @g(ptr byval(i32) @a)
  ret i32 %r
}

define i32 @tgt() {
  %r = call i32 @g(ptr byval(i32) @b)
  ret i32 %r
}

; ERROR: Source is more defined than target
