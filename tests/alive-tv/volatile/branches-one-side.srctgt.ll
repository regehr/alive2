; A volatile load executed on one path only can't be hoisted.
define i32 @src(ptr %p, i1 %c) {
  br i1 %c, label %a, label %m
a:
  %x = load volatile i32, ptr %p
  br label %m
m:
  %r = phi i32 [ %x, %a ], [ 0, %0 ]
  ret i32 %r
}

define i32 @tgt(ptr %p, i1 %c) {
  %x = load volatile i32, ptr %p
  %r = select i1 %c, i32 %x, i32 0
  ret i32 %r
}

; ERROR: Source is more defined than target
