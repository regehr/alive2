; TEST-ARGS: -src-unroll=2 -tgt-unroll=2
; Valid transformation, but rejected.
; %B is in the body of the inner loop (I, B) and exits the outer loop directly.
; Unrolling the outer loop clones %B, but %r gets no entries for those clones.
; %B exits to %E in the 2nd outer iteration, so the result is always 7.

define i32 @src() {
  ret i32 7
}

define i32 @tgt() {
entry:
  br label %O

O:
  %i = phi i32 [ 0, %entry ], [ %i1, %L ]
  br label %I

I:
  %j = phi i32 [ 0, %O ], [ 1, %B ]
  %c = icmp eq i32 %j, 0
  br i1 %c, label %B, label %L

B:
  %d = icmp ne i32 %i, 0
  br i1 %d, label %E, label %I

L:
  %i1 = add i32 %i, 1
  %e = icmp ult i32 %i1, 2
  br i1 %e, label %O, label %E

E:
  %r = phi i32 [ 7, %B ], [ 9, %L ]
  ret i32 %r
}
