; TEST-ARGS: -src-unroll=2 -tgt-unroll=2
; Breaking out of both loops from the inner header: the constant phi entry
; must be duplicated for the outer-loop copies of the inner-loop copies.

define i32 @src(i32 %n) {
entry:
  br label %outer
outer:
  %i = phi i32 [ 0, %entry ], [ %i1, %outer.latch ]
  %i2 = shl i32 %i, 1
  br label %inner
inner:
  %j = phi i32 [ 0, %outer ], [ %j1, %inner.body ]
  %t = add i32 %j, %i2
  %c = icmp eq i32 %t, %n
  br i1 %c, label %exit, label %inner.body
inner.body:
  %j1 = add i32 %j, 1
  %d = icmp ult i32 %j1, 2
  br i1 %d, label %inner, label %outer.latch
outer.latch:
  %i1 = add i32 %i, 1
  %e = icmp ult i32 %i1, 2
  br i1 %e, label %outer, label %exit
exit:
  %r = phi i32 [ 9, %outer.latch ], [ 7, %inner ]
  ret i32 %r
}
define i32 @tgt(i32 %n) {
  %c = icmp ult i32 %n, 4
  %r = select i1 %c, i32 7, i32 9
  ret i32 %r
}
