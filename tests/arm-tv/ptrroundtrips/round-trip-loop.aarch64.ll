; TEST-ARGS: -terse -test-replace-ptrtoint
; a post-increment store in a loop: the phi and the add depend on each other
define void @f(ptr %p, i64 %n) {
entry:
  %i = ptrtoint ptr %p to i64
  br label %loop
loop:
  %a = phi i64 [ %i, %entry ], [ %a2, %loop ]
  %k = phi i64 [ %n, %entry ], [ %k2, %loop ]
  %q = inttoptr i64 %a to ptr
  store i32 0, ptr %q, align 4
  %a2 = add i64 %a, 4
  %k2 = add i64 %k, -1
  %c = icmp eq i64 %k2, 0
  br i1 %c, label %done, label %loop
done:
  ret void
}

; CHECK: phi ptr [ %p, %entry ]
; CHECK: getelementptr i8, ptr
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
