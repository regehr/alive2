; the 7 bytes of padding can't be made of 2-byte fill values
; ERROR: an alignment directive inside 'p' pads with a fill value that doesn't divide the padding
define i64 @f(i64 %a) { ret i64 %a }
