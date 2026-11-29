; ERROR: interrupt handlers are not supported

@g = global i64 0

define void @f() "interrupt"="machine" {
  store i64 1, ptr @g
  ret void
}
