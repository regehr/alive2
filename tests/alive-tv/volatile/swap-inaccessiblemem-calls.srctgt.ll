; Calls that may perform volatile accesses can't be swapped when the function
; has volatile accesses, as that may reorder them.
declare void @f() memory(inaccessiblemem: write) willreturn nounwind
declare void @g() memory(inaccessiblemem: write) willreturn nounwind

define i32 @src(ptr %p) {
  call void @f()
  call void @g()
  %v = load volatile i32, ptr %p
  ret i32 %v
}

define i32 @tgt(ptr %p) {
  call void @g()
  call void @f()
  %v = load volatile i32, ptr %p
  ret i32 %v
}

; ERROR: Source is more defined than target
