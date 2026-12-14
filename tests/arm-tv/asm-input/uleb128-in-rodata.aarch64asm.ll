; XFAIL: Value mismatch
; .uleb128 300 is the bytes 0xac 0x02, so the load reads 0xac; the streamer
; drops .uleb128 and .sleb128 in data sections, so p starts with the 7
define i8 @f() { ret i8 -84 }
