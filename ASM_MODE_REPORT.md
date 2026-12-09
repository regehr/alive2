# Asm mode correctness audit

This audit covers Alive2's asm mode: the target-side memory and value semantics
that `backend-tv` turns on with `config::tgt_is_asm`. In asm mode
`Transform::preprocess` sets `FnAttrs::Asm` on the target, and `isAsmMode()`
checks that attribute.

Every finding was reproduced with `build/backend-tv` at the time of writing. The
`.ll` file is the source. The `.s` file is handwritten target assembly, passed
with `--asm-input`. Run a case as:

```sh
build/backend-tv --backend=riscv64 --asm-input=X.s X.ll   # or --backend=aarch64
```

Findings fall into three groups:

- Findings 1–4 are asm mode proper.
- Finding 5 is in the lifter's stack model.
- Findings 6–7 are general Alive2 gaps that backend-tv also exposes.

A call in an `--asm-input` file is matched to the source by debug line.
`.file 1 "foo.ll"` declares the file, and `.loc 1 N 0` comes just before the
call. N is the 0-based index of the call instruction in the source function.

## Summary

| # | Finding | Effect | Asm-specific |
|---|---------|--------|--------------|
| 1 | Uninitialized target memory reads as 0 | false approval | yes |
| 2 | Returned dangling stack pointer: offset unconstrained | false approval | yes |
| 3 | Alignment inference makes correct unaligned loads UB | false alarm | yes |
| 4 | Sub-byte zext axiom missing for post-call memory | llc output fails to verify | yes |
| 5 | Writes into the caller's frame are invisible | false approval | lifter stack model |
| 6 | Callee's view of local memory is not compared | false approval | no |
| 7 | Callee writes to escaped locals are not modeled | false approval | no |

---

## Asm mode: false approvals

### 1. Uninitialized target memory reads as 0

In asm mode no byte is poison, including an uninitialized byte (`DATA_NONE`, or
a byte from `Byte::mkPoisonByte`). That byte's value field is the constant 0.
An uninitialized stack slot in the target therefore reads as a fixed 0, not as
an arbitrary value. Code that combines stack garbage with a real value passes.

`u3.ll`:
```llvm
define i64 @f(i64 %x) { ret i64 %x }
```

`u3.s` (RV64):
```
.text
.globl f
.type f,@function
f:
ld t0, -8(sp)
or a0, a0, t0
ret
```

`u3a.s` (AArch64, used with `u3.ll` and `--backend=aarch64`):
```
.text
.globl f
.p2align 2
.type f,@function
f:
ldur x1, [sp, #-8]
orr x0, x0, x1
ret
```

Result on both backends: `Transformation seems to be correct!`

Control: change the source to `define i64 @f() { ret i64 1 }` and the target to
`ld a0, -8(sp); ret`. That case is rejected with a value mismatch. The
uninitialized read is therefore a fixed 0, not a nondeterministic value.

Relevant code: `Byte::isPoison`, `Byte::nonPoison`, `TypedByte::isPoison`
(`DATA_NONE` case), and `TypedByte::nonPoison` in `ir/memory.cpp`.

### 2. Returned dangling stack pointer: offset is unconstrained

`Pointer::refined` in asm mode compares local blocks with
`at_least_same_offseting(p1l, p2l, /*any_stack=*/true)`. For stack blocks that
check is just `true`. It drops the block-size and offset equality that non-asm
mode requires. Any pointer derived from the target's stack therefore refines a
returned source alloca, even a pointer far outside the frame.

`lp4.ll`:
```llvm
define ptr @f() {
  %a = alloca i64
  ret ptr %a
}
```

`lp4.s`:
```
.text
.globl f
.type f,@function
f:
addi a0, sp, 2000
ret
```

Result: `Transformation seems to be correct!`. The tgt returns a pointer about 2 KB
above the frame. Results for other targets:

- `li t0, 100000; add a0, sp, t0` is approved.
- `li t0, -100000; add a0, sp, t0` is approved.
- `li a0, 12345` is rejected.

The same transformation at the IR level is rejected in normal mode and approved
in asm mode:

```llvm
define ptr @src() {
  %a = alloca i64
  ret ptr %a
}
define ptr @tgt() {
  %a = alloca i64
  %b = getelementptr i8, ptr %a, i64 100000
  ret ptr %b
}
```

`build/alive-tv` reports `Value mismatch`; `build/alive-tv --tgt-is-asm` reports
`Transformation seems to be correct!`.

The caller can observe the difference by comparing the returned address, for
example against a live global's address.

## Asm mode: correct code rejected or not provable

### 3. Alignment inference makes correct unaligned target loads UB

In asm mode, `Transform::preprocess` walks the source and target CFGs in
lockstep. For each target load or store, it raises the alignment to the minimum
alignment of source accesses of the same width in the matching block. The pass
does not check that the target access uses the same address. A correct
unaligned target access can therefore become UB.

`al1.ll`:
```llvm
define i32 @f(ptr %p) {
  %a = load i32, ptr %p, align 4
  %q = getelementptr i8, ptr %p, i64 4
  %b = load i32, ptr %q, align 4
  %a8 = lshr i32 %a, 8
  %b24 = shl i32 %b, 24
  %r = or i32 %a8, %b24
  ret i32 %r
}
```

`al1.s` (AArch64, `--backend=aarch64`):
```
.text
.globl f
.p2align 2
.type f,@function
f:
ldur w0, [x0, #1]
ret
```

Result: `ERROR: Source is more defined than target`. The lifter emits
`load i32 ... align 1`, but the tgt that Alive2 prints has `align 4`.

Control: change the second source load to `align 1`. The case then verifies,
because the inferred alignment drops to 1.

The positional matching of successors (`src_bb->targets()` zipped with
`tgt_bb->targets()`) can also pair unrelated blocks when the two CFGs differ in
shape.

### 4. Sub-byte zero-extension axiom is missing for memory after a call

In asm mode, initial memory gets an axiom that bytes holding a sub-byte value
are zero-extended (`mkSubByteZExtStoreCond` in
`Memory::mkNonlocalValAxioms`). This matches what the ABI and LLVM codegen
assume, and it lets an unmasked `lbu`/`ldrb` verify against `load i1`. Memory
returned by an unknown call does not get the axiom. llc's own unmasked load
after a call therefore can't be proven.

`sbc.ll` (no `--asm-input`; this is llc's real output):
```llvm
declare void @g(ptr)
define i64 @f(ptr %p) {
  call void @g(ptr %p)
  %v = load i1, ptr %p
  %z = zext i1 %v to i64
  ret i64 %z
}
```

```sh
build/backend-tv --backend=riscv64 sbc.ll
build/backend-tv --backend=aarch64 sbc.ll
```

Result on both backends:
`ERROR: SMT Error: smt tactic failed to show goal to be sat/unsat (incomplete quantifiers)`.
llc emits a plain `lbu a0, 0(s0)` on RV64 and `ldrb w0, [x19]` on AArch64.

Controls:

- The same `load i1` without the call verifies on both backends. So do sub-byte
  loads and stores of i1, i3, i9, i17 and i33.
- The handwritten target `sbc1.s` adds the mask and verifies:

`sbc1.s` (used with `sbc.ll`):
```
.text
.file 1 "foo.ll"
.globl f
.type f,@function
f:
addi sp, sp, -16
sd ra, 8(sp)
sd s0, 0(sp)
mv s0, a0
.loc 1 0 0
call g
lbu a0, 0(s0)
andi a0, a0, 1
ld ra, 8(sp)
ld s0, 0(sp)
addi sp, sp, 16
ret
```

Without the `andi`, this file gives the same SMT error as llc's output.

## Lifter stack model

### 5. Writes into the caller's frame are invisible

The lifter's stack block puts entry sp 256 bytes below the end of the block
(`numStackSlots` 8-byte slots for stack-passed arguments). The block is
target-local, so Alive2 never compares its contents. Writes above entry sp
therefore go unnoticed even when the function has no stack arguments, i.e.
when the target clobbers its caller's frame.

`cf1.ll`:
```llvm
define void @f() { ret void }
```

`cf1.s`:
```
.text
.globl f
.type f,@function
f:
sd zero, 200(sp)
ret
```

Result: `Transformation seems to be correct!`, with the default O3 and with
`--optimize-tgt=sroa`.

A store at `300(sp)`, past the end of the block, is caught under
`--optimize-tgt=sroa` as UB. Under O3 it is approved, because dead-store
elimination deletes the store. That second case is the dead-access issue already
tracked in `tests/riscv-tv/soundness`.

## General Alive2 gaps that backend-tv exposes

The next two findings reproduce in plain alive-tv, with and without
`--tgt-is-asm`. Backend-tv hits them often because codegen regularly passes
stack slots to callees.

### 6. The callee's view of local memory is not compared

`FnCallInput::refinedBy` compares pointer arguments with
`Pointer::fninputRefined` (code comment: `TODO: check block value`). It compares
memory with `Memory::refined`, which only covers non-local blocks. A local
block passed to a callee can therefore hold different contents in source and
target.

`c2.ll`:
```llvm
declare void @g(ptr)
define void @f() {
  %a = alloca i64
  store i64 5, ptr %a
  call void @g(ptr %a)
  ret void
}
```

`c2.s`:
```
.text
.file 1 "foo.ll"
.globl f
.type f,@function
f:
addi sp, sp, -16
sd ra, 8(sp)
li t0, 6
sd t0, 0(sp)
mv a0, sp
.loc 1 2 0
call g
ld ra, 8(sp)
addi sp, sp, 16
ret
```

Result: `Transformation seems to be correct!`. The callee sees 6 instead of 5.

The IR-level version is approved by alive-tv even when the callee's result is
returned:

```llvm
declare i64 @g(ptr)
define i64 @src() {
  %a = alloca i64
  store i64 5, ptr %a
  %r = call i64 @g(ptr %a)
  ret i64 %r
}
define i64 @tgt() {
  %a = alloca i64
  store i64 6, ptr %a
  %r = call i64 @g(ptr %a)
  ret i64 %r
}
```

### 7. Callee writes to escaped locals are not modeled

`Memory::mkCallState` havocs non-local memory only (code comment:
`TODO: handle havoc of local blocks`). After a call, a local passed to the
callee is assumed to be unchanged. In this case the target keeps `x` in the slot
it hands to `g` and reloads it after the call.

`c6.ll`:
```llvm
declare void @g(ptr)
define i64 @f(i64 %x) {
  %a = alloca i64
  call void @g(ptr %a)
  ret i64 %x
}
```

`c6.s`:
```
.text
.file 1 "foo.ll"
.globl f
.type f,@function
f:
addi sp, sp, -32
sd ra, 24(sp)
sd a0, 0(sp)
mv a0, sp
.loc 1 1 0
call g
ld a0, 0(sp)
ld ra, 24(sp)
addi sp, sp, 32
ret
```

Result: `Transformation seems to be correct!`.

The IR-level version is approved by alive-tv:

```llvm
declare void @g(ptr)
define i64 @src() {
  %a = alloca i64
  store i64 5, ptr %a
  call void @g(ptr %a)
  %v = load i64, ptr %a
  ret i64 %v
}
define i64 @tgt() {
  %a = alloca i64
  store i64 5, ptr %a
  call void @g(ptr %a)
  ret i64 5
}
```

alive-tv also doesn't compare the contents of a `malloc` block that is returned
to the caller. In this case the source stores 0 and the target stores 1, and
alive-tv approves it. There is no backend-tv reproducer yet.

```llvm
declare ptr @malloc(i64)
define ptr @src() {
  %p = call ptr @malloc(i64 8)
  store i64 0, ptr %p
  ret ptr %p
}
define ptr @tgt() {
  %p = call ptr @malloc(i64 8)
  store i64 1, ptr %p
  ret ptr %p
}
```

## Areas checked without finding a problem

- Freezing in place of poison: on function return (`State::returnValCached`),
  on call results, and in `AssumeVal`.
- Source parameter attributes such as `range` carried over to the target, where
  they become frozen `!range` assumes.
- Target stores through integer-derived pointers. These are tracked, and memory
  mismatches are reported.
- Returning `select c, null, %alloca`.
- Sub-byte stores and loads in real llc output on both backends, apart from the
  post-call case in finding 4.
- Passing a stack pointer to a call when the target builds that pointer with
  integer arithmetic. The `isLogical` check in `fninputRefined` did not trigger.

The asm-mode pointer-load path in `bytesToValue` cannot be reached from
backend-tv. The lifter always loads `i64` and converts it with `inttoptr`; it
never emits `load ptr`.

## Unresolved

These cases timed out, once even with a 10-minute SMT limit. It is unknown
whether asm mode handles them correctly:

- The source stores an alloca's address to argument memory, and the target
  stores an sp-derived address.
- The source returns `ptrtoint` of an alloca, and the target returns an
  sp-derived integer.
