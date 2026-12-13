; ${:private}, ${:uid}, and ${:comment}
define i64 @f(i64 %a) {
  %r = call i64 asm "b ${:private}x${:uid}\0A${:private}x${:uid}: ${:comment} hi\0Aadd $0, $1, #1", "=r,r"(i64 %a)
  ret i64 %r
}
