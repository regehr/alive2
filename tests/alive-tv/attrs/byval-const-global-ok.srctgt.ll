; Passing a different constant global with the same contents byval is fine.

@a = constant i32 1
@b = constant i32 1

declare i32 @g(ptr byval(i32))

define i32 @src() {
  %r = call i32 @g(ptr byval(i32) @a)
  ret i32 %r
}

define i32 @tgt() {
  %r = call i32 @g(ptr byval(i32) @b)
  ret i32 %r
}
