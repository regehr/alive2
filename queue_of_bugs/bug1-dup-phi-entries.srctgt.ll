; TEST-ARGS: -src-unroll=2 -tgt-unroll=2
; Valid transformation, but rejected.
; %T has two edges to %J, so %p has two entries for %T. After unrolling, both
; must be rewritten to the phi merging the copies of %v, but only the first is;
; the second still refers to %v from the first iteration (%y).
; The loop always exits in the 2nd iteration, where %v = %n.

define i32 @src(i32 noundef %n) {
  %c1 = icmp eq i32 %n, 1
  %c2 = icmp eq i32 %n, 2
  %c = or i1 %c1, %c2
  %r = select i1 %c, i32 %n, i32 0
  ret i32 %r
}

define i32 @tgt(i32 noundef %n) {
entry:
  %y = xor i32 %n, 12345
  br label %H

H:
  %v = phi i32 [ %y, %entry ], [ %n, %H ]
  %first = phi i1 [ true, %entry ], [ false, %H ]
  br i1 %first, label %H, label %T

T:
  switch i32 %n, label %X [
    i32 1, label %J
    i32 2, label %J
  ]

J:
  %p = phi i32 [ %v, %T ], [ %v, %T ]
  ret i32 %p

X:
  ret i32 0
}
