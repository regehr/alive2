; @A's assembly symbol is .LA, and @.LA's is .L.LA. Undoing the .L prefix twice
; would turn the second into @A

@A = private constant i32 7
@.LA = private constant i32 8
declare void @g(ptr, ptr)
define void @f() {
  call void @g(ptr @A, ptr @.LA)
  ret void
}
