; For %i > 1 the index is poison, so the source returns poison, which isn't UB.
; The target loads from up to 4 GB past a 16-byte stack slot, which can fault.
;
; LegalizerHelper's clampVectorIndex masks the index with 15, but the mask isn't
; in the final code. Presumably it was removed because "sub nuw 1, %i" is known
; to be at most 1, which holds only when the result isn't poison. SelectionDAG
; keeps the mask.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
; which reports "Source is more defined than target". Without --global-isel, it
; verifies. (On riscv64, GlobalISel can't legalize this function.)
;
; found in CodeGen/AArch64/pr88959.ll, f

define i8 @f(<16 x i8> %v, i32 noundef %i) {
  %s = sub nuw i32 1, %i
  %r = extractelement <16 x i8> %v, i32 %s
  ret i8 %r
}
