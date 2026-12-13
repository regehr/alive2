; the lifter names the block after the ret #fallthrough1
; ERROR: the label '#fallthrough1' clashes with a name the lifter uses
define i64 @f(i64 %a) { ret i64 %a }
