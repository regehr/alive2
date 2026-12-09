; https://github.com/AliveToolkit/alive2/issues/1325
; alive-exec used to hit an assertion in Memory::alloc on global variables.
target datalayout = "e-p:64:64:64-i32:32:32"

@value = global i32 41
@value_ptr = global ptr @value
@aggregate = global { i32, [2 x i8] } { i32 7, [2 x i8] c"hi" }

define void @main() {
  %initial = load i32, ptr @value
  store i32 42, ptr @value
  %ptr = load ptr, ptr @value_ptr
  %updated = load i32, ptr %ptr
  %aggregate_value = load { i32, [2 x i8] }, ptr @aggregate
  ret void
}

; CHECK: Returned
; CHECK-NOT: UB triggered
