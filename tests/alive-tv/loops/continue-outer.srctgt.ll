; TEST-ARGS: -src-unroll=2 -tgt-unroll=2
; The inner loop exits both to the outer header and to the outer latch, and %p
; takes %v from the latch. The outer header must not be used to merge %v.
; The loops are in tgt so that both wrong and poison values are detected.

define i32 @src(i32 noundef %n) {
  %c = icmp ult i32 %n, 2
  %r = select i1 %c, i32 14, i32 22
  ret i32 %r
}

define i32 @tgt(i32 noundef %n) {
entry:
  br label %outer
outer:
  %i = phi i32 [ 0, %entry ], [ %i1, %inner ], [ %i1, %latch ]
  %s = phi i32 [ 0, %entry ], [ %s1, %inner ], [ %s1, %latch ]
  %p = phi i32 [ 0, %entry ], [ 7, %inner ], [ %v, %latch ]
  %s1 = add i32 %s, %p
  %i1 = add i32 %i, 1
  %oc = icmp ult i32 %i, 2
  br i1 %oc, label %inner, label %exit
inner:
  %j = phi i32 [ 0, %outer ], [ %j1, %body ]
  %v = add i32 %j, 10
  %c = icmp eq i32 %j, %n
  br i1 %c, label %outer, label %body
body:
  %j1 = add i32 %j, 1
  %d = icmp ult i32 %j1, 2
  br i1 %d, label %inner, label %latch
latch:
  br label %outer
exit:
  ret i32 %s1
}
