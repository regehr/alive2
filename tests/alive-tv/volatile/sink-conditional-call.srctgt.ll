; A volatile access can't be moved across a call that may perform volatile
; accesses, even if the call is only executed on some paths.
declare void @f() memory(inaccessiblemem: write) willreturn nounwind

define i32 @src(ptr %p, i1 %c) {
  br i1 %c, label %a, label %m
a:
  call void @f()
  br label %m
m:
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p, i1 %c) {
  %v = load volatile i32, ptr %p
  br i1 %c, label %a, label %m
a:
  call void @f()
  br label %m
m:
  ret i32 %v
}

; ERROR: Source is more defined than target
