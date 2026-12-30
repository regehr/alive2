; CHECK: ERROR: more than one global in the source has the assembly symbol '.LA'

; both globals are called .LA in the assembly

@A = private constant i32 7
@.LA = external dso_local constant i32
define ptr @f() {
  ret ptr @.LA
}
