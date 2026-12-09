; ERROR: Target's return value is more undefined

declare void @g(i1)

define i32 @src() {
  %x = freeze i1 poison
  call void @g(i1 %x)
  %r = select i1 %x, i32 undef, i32 0
  ret i32 %r
}

define i32 @tgt() {
  call void @g(i1 false)
  ret i32 undef
}
