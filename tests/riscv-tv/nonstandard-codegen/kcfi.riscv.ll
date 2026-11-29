; ERROR: kcfi not supported

define i64 @f(i64 %a)  {
  %r = add i64 %a, 1
  ret i64 %r
}

!llvm.module.flags = !{!0}
!0 = !{i32 4, !"kcfi", i32 1}
