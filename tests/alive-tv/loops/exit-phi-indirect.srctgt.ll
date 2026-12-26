; TEST-ARGS: -src-unroll=2 -tgt-unroll=2
; Loop l1 exits to l2 both directly and through %w, so a phi in l2 with just
; the direct exits can't provide the value of %v for the backedge of l2.
; The loops are in tgt so that both wrong and poison values are detected.

define i32 @src(i32 noundef %a, i32 noundef %b) {
  %a0 = icmp eq i32 %a, 0
  %b0 = icmp eq i32 %b, 0
  %c = or i1 %a0, %b0
  %r = select i1 %c, i32 100, i32 101
  ret i32 %r
}

define i32 @tgt(i32 noundef %a, i32 noundef %b) {
entry:
  br label %l1
l1:
  %i = phi i32 [ 0, %entry ], [ %i1, %l1.latch ]
  %v = add i32 %i, 100
  %ca = icmp eq i32 %i, %a
  br i1 %ca, label %l2, label %l1.latch
l1.latch:
  %i1 = add i32 %i, 1
  %c1 = icmp eq i32 %i, %b
  %c2 = icmp eq i32 %i, 1
  %cb = or i1 %c1, %c2
  br i1 %cb, label %w, label %l1
w:
  br label %l2
l2:
  %p = phi i32 [ %v, %l1 ], [ %v, %w ], [ %v, %l2 ]
  %k = phi i32 [ 0, %l1 ], [ 0, %w ], [ %k1, %l2 ]
  %k1 = add i32 %k, 1
  %d = icmp ult i32 %k1, 2
  br i1 %d, label %l2, label %exit
exit:
  ret i32 %p
}
