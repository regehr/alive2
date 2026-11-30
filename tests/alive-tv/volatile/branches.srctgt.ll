; Hoisting identical volatile loads out of both branches is fine.
define i32 @src(ptr %p, i1 %c) {
  br i1 %c, label %a, label %b
a:
  %x = load volatile i32, ptr %p
  br label %m
b:
  %y = load volatile i32, ptr %p
  br label %m
m:
  %r = phi i32 [ %x, %a ], [ %y, %b ]
  ret i32 %r
}

define i32 @tgt(ptr %p, i1 %c) {
  %r = load volatile i32, ptr %p
  ret i32 %r
}
