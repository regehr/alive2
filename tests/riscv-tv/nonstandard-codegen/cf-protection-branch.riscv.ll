; ERROR: cf-protection-branch not supported

define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}

!llvm.module.flags = !{!0, !1}
!0 = !{i32 8, !"cf-protection-branch", i32 1}
!1 = !{i32 1, !"cf-branch-label-scheme", !"unlabeled"}
