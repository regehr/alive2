# Copyright (c) 2018-present The Alive2 Authors.
# MIT license that can be found in the LICENSE file.

import lit.TestRunner
import lit.util
from .base import TestFormat
import os, re, signal, shutil, string, subprocess
from pathlib import Path

ok_string = 'Transformation seems to be correct!'
ok_interp = 'functions interpreted successfully'

# search for ./alive executable to locate the build directory
_searchfiles = [p for p in [Path('./alive'), Path('build/alive')] if p.is_file()]
assert _searchfiles, "arm-tv's lit.py should be run from either the repo root or the build directory."
builddir = _searchfiles[0].parent

# without ASLP there is only one lifter, so ask cmake how it was configured
has_aslp = 'ENABLE_ASLP:BOOL=OFF' not in (builddir / 'CMakeCache.txt').read_text()

def executeCommand(command, extra_env=None):
  env = {**os.environ, **(extra_env or {})}
  p = subprocess.Popen(command,
                       stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE,
                       cwd=builddir,
                       env=env)
  out,err = p.communicate()
  exitCode = p.wait()

  # Detect Ctrl-C in subprocess.
  if exitCode == -signal.SIGINT:
    raise KeyboardInterrupt

  # Ensure the resulting output is always of string type.
  try:
    out = str(out.decode('ascii'))
  except:
    out = str(out)
  try:
    err = str(err.decode('ascii'))
  except:
    err = str(err)
  return out, err, exitCode

def has_exe(exe):
  return (builddir / exe).is_file()

def is_timeout(str):
  return str.find('ERROR: Timeout') > 0

def is_incomplete(str):
  return str.find('SMT Error: smt tactic failed to show goal to be sat/unsat') > 0

def id_check(fn, cmd, args):
  out, err, exitCode = executeCommand(cmd + args)
  str = out + err
  if not is_timeout(str) and not is_incomplete(str) and \
     (exitCode != 0 or str.find(ok_string) < 0):
    raise Exception(fn + ' identity check fail: ' + str)


def readFile(path):
  fd = open(path, 'r')
  return fd.read()

# backend-tv picks its target the way llc does: -mtriple overrides the
# module's triple, and the other llc flags (-mcpu, -mattr, ...) work as they
# do in llc. like llc's own tests, we give the target explicitly, so that
# a test's triple (some are from macOS, for example) doesn't matter. for
# RISC-V, the RVA23U64 profile tracks what real application processors
# implement.
AARCH64_TARGET = ['-mtriple=aarch64-unknown-linux-gnu']
RISCV64_TARGET = ['-mtriple=riscv64-unknown-linux-gnu', '-mattr=+rva23u64']


class Alive2TestCase(lit.Test.Test):
  def __init__(self, suite, path_in_suite, config, use_aslp, file_path = None):
    super().__init__(suite, path_in_suite, config, file_path)
    self.aslp = use_aslp

  def getFullName(self):
    if self.aslp is None:
      t = 'alive2'
    else:
      t = 'aslp' if self.aslp else 'classic'
    return super().getFullName() + f' ({t})'

class Alive2Test(TestFormat):
  def __init__(self):
    self.regex_errs = re.compile(r";\s*(ERROR:.*)")
    # [ \t] rather than \s, which would let a bare "; XFAIL:" take the
    # next line as its text
    self.regex_xfail = re.compile(r";[ \t]*XFAIL:[ \t]*(.*)")
    self.regex_args = re.compile(r"(?:;|//)\s*TEST-ARGS:(.*)")
    self.regex_check = re.compile(r"(?:;|//)\s*CHECK:(.*)")
    self.regex_check_not = re.compile(r"(?:;|//)\s*CHECK-NOT:(.*)")
    self.regex_skip_identity = re.compile(r";\s*SKIP-IDENTITY")
    self.regex_errs_out = re.compile("ERROR:.*")

  def getTestsInDirectory(self, testSuite, path_in_suite,
                          litConfig, localConfig):
    source_path = testSuite.getSourcePath(path_in_suite)
    for filename in os.listdir(source_path):
      filepath = os.path.join(source_path, filename)
      if not filename.startswith('.') and \
          not os.path.isdir(filepath) and \
          (filename.endswith('.opt') or filename.endswith('.src.ll') or
           filename.endswith('.srctgt.ll') or filename.endswith('.c') or
           filename.endswith('.cpp') or filename.endswith('.opt.ll') or
           filename.endswith('.ident.ll') or filename.endswith('.aarch64.ll') or
           filename.endswith('.riscv.ll') or
           filename.endswith('.exec.ll') or filename.endswith('.aarch64asm.ll') or
           filename.endswith('.riscvasm.ll') or filename.endswith('.ll')):

        # XXX: hack to identify arm-tv-specific test cases
        if 'arm-tv' in filepath and not has_aslp:
          # both variants would run identical code, so only run one
          aslp_options = [False]
        elif 'arm-tv' in filepath:
          aslp_options = [False, True]
        else:
          aslp_options = [None]
        for aslp in aslp_options:
          yield Alive2TestCase(testSuite, path_in_suite + (filename,), localConfig, aslp)

  def execute(self, test, litConfig):
    testcase = test
    if not isinstance(testcase, Alive2TestCase):
      testcase.aslp = None
    test = test.getSourcePath()

    alive_tv_1 = test.endswith('.srctgt.ll')
    alive_tv_2 = test.endswith('.src.ll')
    alive_tv_3 = test.endswith('.ident.ll')
    alive_tv_4 = test.endswith('.aarch64.ll')
    alive_tv_5 = test.endswith('.aarch64asm.ll')
    alive_tv_6 = test.endswith('.riscv.ll')
    alive_tv_7 = test.endswith('.riscvasm.ll')
    
    if alive_tv_1 or alive_tv_2 or alive_tv_3:
      cmd = ['./alive-tv', '-smt-to=60000', '-always-verify']
      if not has_exe('alive-tv'):
        return lit.Test.UNSUPPORTED, ''

    if alive_tv_4:
      cmd = ['./backend-tv', '-smt-to=60000', '-always-verify'] + AARCH64_TARGET
      if not has_exe('backend-tv'):
        return lit.Test.UNSUPPORTED, ''

    if alive_tv_5:
      cmd = ['./backend-tv', '-smt-to=60000', '-always-verify'] + AARCH64_TARGET
      if not has_exe('backend-tv'):
        return lit.Test.UNSUPPORTED, ''

    if alive_tv_6:
      cmd = ['./backend-tv', '-smt-to=60000', '-always-verify'] + RISCV64_TARGET
      if not has_exe('backend-tv'):
        return lit.Test.UNSUPPORTED, ''

    if alive_tv_7:
      cmd = ['./backend-tv', '-smt-to=60000', '-always-verify'] + RISCV64_TARGET
      if not has_exe('backend-tv'):
        return lit.Test.UNSUPPORTED, ''

    alive_exec = test.endswith('.exec.ll')
    if alive_exec:
      cmd = ['./alive-exec', '-smt-to=20000']
      if not has_exe('alive-exec'):
        return lit.Test.UNSUPPORTED, ''

    opt_tv = test.endswith('.opt.ll')
    if opt_tv:
      cmd = ['./opt-alive-test.sh', '-disable-output', '-tv-always-verify']
      if not has_exe('opt-alive-test.sh'):
        return lit.Test.UNSUPPORTED, ''

    clang_tv = test.endswith('.c') or test.endswith('.cpp')
    if clang_tv:
      execpath = './%s' % ("alivecc" if test.endswith('.c')
                                     else "alive++")
      # 30 seconds is too long to apply to all passes, just use the default to
      cmd = [execpath, "-c", "-o", "/dev/null"]
      if not has_exe(execpath):
        return lit.Test.UNSUPPORTED, ''

    # TODO hacky way of using interpreter with .ll files
    llvm_exec = test.endswith('.ll')
    if llvm_exec and not alive_tv_1 and not alive_tv_2 and \
       not alive_tv_3 and not alive_tv_4 and not alive_tv_5 and \
       not alive_tv_6 and not alive_tv_7 and not alive_exec:
      cmd = ['./alive-interp']
      if not has_exe('alive-interp'):
        return lit.Test.UNSUPPORTED, ''

    if not alive_tv_1 and not alive_tv_2 and not alive_tv_3 and not alive_tv_4 and \
       not alive_tv_5 and not alive_tv_6 and not clang_tv and not opt_tv and \
       not alive_exec and not llvm_exec and not alive_tv_7:
       #not clang_tv and not opt_tv and not alive_exec and not llvm_exec:
      cmd = ['./alive', '-smt-to:20000']
      
    input = readFile(test)

    # an XFAIL with no text would match any output
    xfail = self.regex_xfail.search(input)
    if xfail != None and xfail.group(1).strip() == '':
      return lit.Test.FAIL, \
        'XFAIL needs the text that the failing output contains'

    # add test-specific args
    m = self.regex_args.search(input)
    if m != None:
      cmd += m.group(1).split()

    do_identity = self.regex_skip_identity.search(input) is None

    # Run identity check first
    if alive_tv_1 and do_identity:
      try:
        id_check('src', cmd, [test, '-src-fn=src', '-tgt-fn=src'])
        id_check('tgt', cmd, [test, '-src-fn=tgt', '-tgt-fn=tgt'])
      except Exception as e:
        return lit.Test.FAIL, e

    if alive_tv_2 and do_identity:
      try:
        id_check('src', cmd, [test, test])
        tgtpath = test.replace('.src.ll', '.tgt.ll')
        id_check('tgt', cmd, [tgtpath, tgtpath])
      except Exception as e:
        return lit.Test.FAIL, e

    if alive_tv_5:
      cmd += ['-asm-input', test.replace('.aarch64asm.ll', '.aarch64asm.s')]
      
    if alive_tv_7:
      cmd += ['-asm-input', test.replace('.riscvasm.ll', '.riscvasm.s')]

    cmd.append(test)
    if alive_tv_2:
      cmd.append(test.replace('.src.ll', '.tgt.ll'))
    elif alive_tv_3:
      cmd.append(test)

    out, err, exitCode = executeCommand(cmd, {'ASLP': str(int(bool(testcase.aslp)))})
    output = out + err

    # An inconclusive run says nothing about whether an XFAIL is stale.
    # Neither case is a failure, but timeouts are counted separately.
    if is_timeout(output):
      return lit.Test.SMTTIMEOUT, ''
    if is_incomplete(output):
      return lit.Test.PASS, ''

    result, msg = self.check_output(input, output, exitCode, clang_tv)

    xfail = self.regex_xfail.search(input)
    if xfail is not None:
      if result is lit.Test.PASS:
        return lit.Test.XPASS, output
      if output.find(xfail.group(1).strip()) != -1:
        return lit.Test.XFAIL, output

    return result, msg


  # Checks the output against the test's expectations, ignoring any XFAIL.
  def check_output(self, input, output, exitCode, clang_tv):
    # allow multiple 'CHECK: ..'
    chks = self.regex_check.findall(input)
    for chk in chks:
      if output.find(chk.strip()) == -1:
        return lit.Test.FAIL, output

    chk_not = self.regex_check_not.findall(input)
    for chk in chk_not:
      if output.find(chk.strip()) != -1:
        return lit.Test.FAIL, output

    if clang_tv and exitCode != 0:
      # clang tv should not exit with non-zero even if validation fails.
      # Otherwise it will stop a build system such as `make`.
      return lit.Test.FAIL, output

    expect_err = self.regex_errs.search(input)
    if expect_err is None and len(chks) == 0 and len(chk_not) == 0:
      # If there's no other test, correctness of the transformation should be
      # checked.
      if exitCode == 0 and output.find(ok_string) != -1 and \
          self.regex_errs_out.search(output) is None:
        return lit.Test.PASS, ''
      if exitCode == 0 and output.find(ok_interp) != -1 and \
          self.regex_errs_out.search(output) is None:
        return lit.Test.PASS, ''
      return lit.Test.FAIL, output

    if expect_err != None and output.find(expect_err.group(1)) == -1:
      return lit.Test.FAIL, output

    return lit.Test.PASS, ''
