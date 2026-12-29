# Queue of bugs

Reproducers for bugs that haven't been fixed yet. Delete a file (and its entry
here) once it stops triggering. Last checked: 2026-12-28.

Commands are run from the top of the repo. In the tables, "arm" and "rv64" mean:

    build/backend-tv -mtriple=aarch64-unknown-linux-gnu <file>
    build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 <file>

and "gisel" means to add `-global-isel`.

## LLVM bugs

backend-tv is right to reject these. The files with `gisel` in their names need
`--global-isel` added to the command, and verify without it.

| File | Fails on | Result | Problem |
|---|---|---|---|
| `aarch64-constant-load-hoisted-above-call.ll` | arm | Source is more defined than target | load from a constant global moved above a call that may not return; reported as [issue 257047](https://github.com/llvm/llvm-project/issues/257047) |
| `aarch64-copysign-half-snan.ll` | arm | Value mismatch | `copysign` on `half` quiets SNaNs |
| `aarch64-fcmp-nsz-select-zero.ll` | arm | Value mismatch | `nsz` on an `fcmp` is applied to the `select` that uses it; either LLVM or LangRef needs to change |
| `aarch64-freeze-two-values.ll` | arm | Source is more defined than target | two uses of one frozen value see different values; known class of bug, see [PR 249369](https://github.com/llvm/llvm-project/pull/249369) |
<<<<<<< Updated upstream
| `aarch64-gisel-extractelement-poison-index.ll` | arm | Source is more defined than target | `extractelement` with a poison index loads from outside the stack slot |
| `aarch64-gisel-returned-fp-arg-clobbers-x0.ll` | arm | Source is more defined than target | x0 is assumed to survive a call whose first argument is a `returned` float |
| `aarch64-gisel-select-minnum-snan.ll` | arm | Value mismatch | `x < 1.0 ? x : 1.0` becomes `fminnm`, which returns NaN instead of 1.0 for an SNaN |
| `aarch64-gisel-smax-undef.ll` | arm | Value mismatch | expansion of `smax` on `i81` uses an undef operand twice without freezing it |
| `aarch64-gisel-urem-undef-lane.ll` | arm | Value mismatch | expansion of vector `urem` by a constant uses an undef lane more than once without freezing it |
=======
| `aarch64-gisel-insertelement-poison-index-oob.ll` | arm gisel | Source is more defined than target | `insertelement` with a poison index stores out of bounds; same cause as `gisel-extractelement-poison-index-oob.ll` |
>>>>>>> Stashed changes
| `aarch64-maxnum-snan-fcmp.ll` | arm | Value mismatch | `maxnum` wrongly assumed not to return NaN; reported as [issue 238134](https://github.com/llvm/llvm-project/issues/238134) |
| `bf16-bug.ll` | rv64 | Value mismatch | `sitofp` to `bfloat` rounds twice; verifies with `+zfbfmin`; reported as [issue 234116](https://github.com/llvm/llvm-project/issues/234116) |
| `funnel-shift-undef-vector-amount.ll` | arm, rv64 | Value mismatch | expansion of a vector funnel shift uses an undef amount twice without freezing it |
<<<<<<< Updated upstream
| `gisel-fshl-undef-amount.ll` | arm, rv64 | Value mismatch | expansion of a scalar funnel shift uses an undef amount more than once without freezing it |
| `gisel-select-minmax-signed-zero.ll` | arm, rv64 | Value mismatch | `x < 0.0 ? 0.0 : x` becomes `fmax`, which returns +0.0 instead of -0.0 for x = -0.0 |
| `riscv64-gisel-bfloat-nan-box.ll` | rv64 | Source is more defined than target | returned `bfloat` isn't NaN-boxed: `fmv.w.x` is used on a 16-bit value |
| `riscv64-gisel-usub-sat-undef.ll` | rv64 | Value mismatch | expansion of `usub.sat` uses an undef operand twice without freezing it |
=======
| `gisel-extractelement-poison-index-oob.ll` | arm gisel, rv64 gisel | Source is more defined than target | `extractelement` with a poison index loads out of bounds, since the index is masked without freezing it; reported as [issue 257246](https://github.com/llvm/llvm-project/issues/257246) |
>>>>>>> Stashed changes

## Alive2 bugs

These reproduce with plain `build/alive-tv <file>`, plus the flags shown.

### Crashes

| File | Problem |
|---|---|
| `alive2-crash-allockind-no-allocsize.ll` | `allockind("alloc")` without `allocsize`: `isValid()` assertion |
| `alive2-crash-call-noalias-mismatch.ll` | only the target's calls return `noalias`: assertion in `FunctionExpr::add`. Also has a backend-tv side, see below |

### False alarms (correct, but rejected)

| File | Flags | Problem |
|---|---|---|
| `bug1-dup-phi-entries.srctgt.ll` | `-src-unroll=2 -tgt-unroll=2` | unroller patches only the first of two phi entries for the same predecessor |
| `bug2-inner-body-exit.srctgt.ll` | `-src-unroll=2 -tgt-unroll=2` | unroller adds no phi entries for clones of an inner loop's body block that exits the outer loop |
| `bug4.ll` | | calls that only access inaccessible memory may free other blocks. This looks deliberate in Alive2, and LangRef isn't explicit, so check that it's really a bug |
| `ld_split_min.ll` | `--tgt-is-asm` | asm mode: loading a pointer from mismatched pointer bytes gives the wrong address (GAPS.md, 5.P). Correctly rejected without the flag |
| `ld_split.ll` | `--tgt-is-asm` | same bug as `ld_split_min.ll`, but doesn't depend on the initial memory |
| `master-false-alarm-argmem-inaccessiblemem-reorder.srctgt.ll` | | store moved across a call that reads only argument and inaccessible memory |
| `master-false-alarm-indirect-inaccessiblemem-reorder.srctgt.ll` | | indirect call that reads only inaccessible memory swapped with a call that can't write it |
| `master-false-alarm-weaken-memory-none.srctgt.ll` | | target weakens `memory(none)` on a call to `memory(read)` |

### Missed alarms (wrong, but accepted)

For these, "Transformation seems to be correct!" means that the bug is still
there.

| File | Problem |
|---|---|
| `bug5.ll` | `!dereferenceable` on a `writeonly` pointer is treated as UB, so the source is always UB. Should be "Mismatch in memory" |
| `bug6.ll` | any function that calls `valloc` can be refined by anything: `known_fns.cpp` sets the alignment to 4096 without setting `FnAttrs::Align` |
| `master-missed-alarm-indirect-calls-equal.srctgt.ll` | two indirect calls are assumed to return the same value despite a store in between |

The two `master-*-indirect-*` bugs both come from `.isTrue()` checks on memory
attributes that are symbolic for unknown functions, so they may be worth
fixing together.

## backend-tv bugs

No file is only a backend-tv bug at present. One is partly:

- `alive2-crash-call-noalias-mismatch.ll`: for self-recursive functions, the O3
  run on the lifted target infers attributes such as `noalias` from the lifted
  body and puts them on the recursive calls. The file's comment has an example
  that triggers this through backend-tv; the file itself is for alive-tv.
