; CHECK: ERROR: global symbol '.Ltmp0' not found
; ADR of a code label has no lifted address

define ptr @f() {
  ret ptr null
}
