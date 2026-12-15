# Collaboration preferences

When making a change that goes beyond the user's instructions or
requested scope, explicitly identify the change and explain why it is
needed. This includes supporting fixes to tests, tooling, or
infrastructure. Explain these changes in progress updates and in the
final response.

Never interact with git unless the user explicitly requests git
commands OR the git commands are read-only ones such as status, diff,
and log. You must not issue any command that changes the git state,
including doing this through other tools as a substitute for running
git commands.

When you find a bug in the code, always prefer to accompany your
report with an executable test case. Take some time to reduce these
test cases before presenting them to the user, so that they are as
easy as possible to understand.

Do not change the Alive2 core without asking the user first.

# Background Information

When you need to refer to one of these resources, always prefer the
local copy over doing web requests:
- the LLVM source tree and LangRef.md, in /Users/regehr/llvm-project-regehr/llvm
- the 64-bit RISC-V ISA specification, in /Users/regehr/riscv-isa-manual
- the 64-bit RISC-V ABI specification, in /Users/regehr/riscv-elf-psabi-doc
- the AArch64 ISA specification, in /Users/regehr/ISA_A64_xml_A_profile-2026-09
- the AArch64 ABI specification, in /Users/regehr/abi-aa

While working on this tool, we must be super careful to treat these
documents as the source of authoritative truth. The LLVM source code
is *not* the authority, since we are looking for bugs in it. However,
in some cases where nothing is documented officially, we will choose
to mirror the LLVM source code's behavior. But these are case-by-case
and must be run past the user.

Do not run the full test suite for this branch of Alive2, it is huge
and takes a long time. You may run a limited subset of the tests, or
else ask the user to run the full suite (he will often use a much more
capable remote machine to do this).

backend-tv can directly process assembly language using the --asm-input
command line flag.

# Running lit tests

Do not modify the files under tests/lit.

NEVER pass more than one test *file* to lit in a single invocation.
Our lit fork hangs forever when you do: tests named as files get no
" (classic)"/" (alive2)" suffix, display.py throws on the second
printed result, the exception kills multiprocessing's result-handler
thread, and lit then spins at 100% CPU with no backend-tv child,
waiting forever. Instead:

- To run whole directories, pass the directories:
  `cd build && python3 ../tests/lit/lit.py -s -j32 ../tests/arm-tv/misc`
  or `./arm-tests.sh misc`, `./riscv-tests.sh loads`.
- To run a set of individual tests, pass the directory that contains
  them and pick them with --filter (a regex matched against the test
  name), e.g.
  `python3 ../tests/lit/lit.py -v --filter='misc/(bicsx|bswap-32)\.aarch64\.ll' ../tests/arm-tv/misc`
  or `./arm-tests.sh -v '--filter=misc/(bicsx|bswap-32)\.aarch64\.ll' misc`
  (the wrappers only accept flags as a single `-...` argument).
- Passing exactly one test file is fine.

If a lit run still seems hung, check whether a backend-tv / alive-tv
child is running. If one is, a test is just slow: lit's --timeout is
NOT enforced by our Alive2Test format, and -smt-to only bounds each
solver query. Stop only lit processes you started, by PID.

Don't pipe a long lit run into `head`: lit keeps running after the
pipe closes. Redirect to a file in your scratchpad and read that.
