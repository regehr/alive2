; asm goto with two labels: a three-way compare
define i32 @f(i64 %a, i64 %b) {
  callbr void asm "blt $0, $1, ${2:l}\0Abeq $0, $1, ${3:l}", "r,r,!i,!i"(i64 %a, i64 %b) to label %gt [label %lt, label %eq]
lt:
  ret i32 -1
eq:
  ret i32 0
gt:
  ret i32 1
}
