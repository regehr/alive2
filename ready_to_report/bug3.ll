; Bug 3: Memory::refined clamps the may-alias range for nonlocal blocks to
; min(next_nonlocal_bid, num_nonlocals)-1 instead of
; min(next_nonlocal_bid-1, max_program_nonlocal_bid()). The target's
; inttoptr advances its counter past the source's budget, so when matching the
; @r calls the range includes @ia's inaccessible block (bid 1), whose contents
; differ because the calls were reordered.
; Expected: correct. Actual: "Source is more defined than target".
declare void @ia() memory(inaccessiblemem: readwrite) willreturn nounwind
declare void @r() memory(read, inaccessiblemem: none) willreturn nounwind

define i1 @src(i64 %i) {
  %c = icmp eq i64 %i, 0
  call void @ia()
  call void @r()
  ret i1 %c
}

define i1 @tgt(i64 %i) {
  %z = inttoptr i64 %i to ptr
  %c = icmp eq ptr %z, null
  call void @r()
  call void @ia()
  ret i1 %c
}
