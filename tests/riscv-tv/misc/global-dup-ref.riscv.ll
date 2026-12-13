; A data initializer that refers to a local (.L) symbol twice must refer to one
; lifted global, not two copies of it

@.str = private constant [4 x i8] c"abc\00"
@tab = constant [2 x ptr] [ptr @.str, ptr @.str]

define i1 @f() {
  %p = load ptr, ptr @tab
  %q = load ptr, ptr getelementptr (i8, ptr @tab, i64 8)
  %c = icmp eq ptr %p, %q
  ret i1 %c
}
