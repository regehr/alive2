; CHECK: 1 correct transformations

; The eight calls to @g become a single call whose argument is
; computed from the case number.
declare void @g(i32)
define void @f(i32 %x) {
  switch i32 %x, label %d [ i32 0, label %c0
                            i32 1, label %c1
                            i32 2, label %c2
                            i32 3, label %c3
                            i32 4, label %c4
                            i32 5, label %c5
                            i32 6, label %c6
                            i32 7, label %c7 ]
c0: call void @g(i32 3)
  br label %d
c1: call void @g(i32 8)
  br label %d
c2: call void @g(i32 13)
  br label %d
c3: call void @g(i32 18)
  br label %d
c4: call void @g(i32 23)
  br label %d
c5: call void @g(i32 28)
  br label %d
c6: call void @g(i32 33)
  br label %d
c7: call void @g(i32 38)
  br label %d
d:
  ret void
}
