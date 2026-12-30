; A private global that is only referred to by another global's initializer

@A = private constant i32 7
@tab = dso_local constant [2 x ptr] [ptr @A, ptr @A]

define i1 @f() {
  %p = load ptr, ptr @tab
  %q = load ptr, ptr getelementptr (i8, ptr @tab, i64 8)
  %c = icmp eq ptr %p, %q
  ret i1 %c
}
