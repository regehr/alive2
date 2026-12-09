; with a frame pointer, the CFA directives don't describe how deep the
; frame goes, so its size has to come from the code generator. this frame
; is a bit more than 2048 bytes, the old fallback size, while the alloca
; alone is not
declare void @g(ptr)

define i32 @f(i32 %a) "frame-pointer"="non-leaf" {
  %p = alloca [510 x i32]
  call void @g(ptr %p)
  %q = getelementptr i32, ptr %p, i32 %a
  %v = load i32, ptr %q
  ret i32 %v
}
