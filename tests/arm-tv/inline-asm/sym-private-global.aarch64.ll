; llc prints the operand as .LA, and so must the source side's copy of the asm

@A = private constant i32 7
define i64 @f() {
  %r = call i64 asm "adrp $0, $1\0Aadd $0, $0, :lo12:$1", "=r,S"(ptr @A)
  ret i64 %r
}
