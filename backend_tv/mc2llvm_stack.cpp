/*
 * stack memory that a call doesn't preserve.
 *
 * A callee may overwrite two parts of the stack: everything below SP at the
 * call, where its own frame goes, and the stack slots its arguments were
 * passed in. AAPCS64 says "A callee is permitted to modify any stack space
 * used for receiving parameter values from the caller". The RISC-V psABI
 * says that "Procedures must not rely upon the persistence of
 * stack-allocated data whose addresses lie below the stack pointer", and
 * doesn't say who owns the argument slots; LLVM's tail calls reuse them.
 *
 * Alive2 assumes that a call leaves local memory alone, so the lifter has to
 * overwrite these bytes itself. That needs the value of SP at each call,
 * which isn't known while lifting, since SP lives in memory then, like any
 * other register. So doCall() leaves a marker, and clobberStackAtCalls()
 * replaces the markers with stores once the whole function is lifted.
 *
 * Code from llc almost never reads such a byte back, and extra stores slow
 * the solver down. So only bytes that the function both writes and reads are
 * overwritten: without a write, a byte has no useful value to lose.
 */

#include "backend_tv/mc2llvm.h"
#include "backend_tv/stack_addresses.h"
#include "llvm_util/llvm_optimizer.h"

#include "llvm/Analysis/AssumptionCache.h"
#include "llvm/Analysis/LoopInfo.h"
#include "llvm/Analysis/TargetLibraryInfo.h"
#include "llvm/Analysis/ValueTracking.h"
#include "llvm/IR/Dominators.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/ValueMapper.h"

using namespace std;
using namespace lifter;
using namespace llvm;

namespace {

// byte ranges [first, second), as offsets from the bottom of the stack block
using Ranges = vector<pair<int64_t, int64_t>>;

constexpr int64_t wholeStart = INT64_MIN, wholeEnd = INT64_MAX;

void normalize(Ranges &rs) {
  std::sort(rs.begin(), rs.end());
  Ranges res;
  for (auto &r : rs) {
    if (!res.empty() && r.first <= res.back().second)
      res.back().second = max(res.back().second, r.second);
    else
      res.push_back(r);
  }
  rs = std::move(res);
}

// what a and b (both normalized) have in common in [0, limit)
Ranges intersect(const Ranges &a, const Ranges &b, int64_t limit) {
  Ranges res;
  for (auto &x : a)
    for (auto &y : b) {
      auto lo = max({x.first, y.first, (int64_t)0});
      auto hi = min({x.second, y.second, limit});
      if (lo < hi)
        res.push_back({lo, hi});
    }
  normalize(res);
  return res;
}

} // namespace

void mc2llvm::markCallStack(uint64_t argBytes) {
  auto i64 = getIntTy(64);
  if (!callStackMarker)
    // an opaque function, gone again before the lifted code is optimized
    callStackMarker = Function::Create(
        FunctionType::get(Type::getVoidTy(Ctx), {i64}, false),
        GlobalValue::ExternalLinkage, "__backend_tv_call_stack", LiftedModule);
  auto *sp = createLoad(i64, RegFile[stackPointerReg().id()]);
  auto *marker = CallInst::Create(callStackMarker, {sp}, "", LLVMBB);
  callStackMarkers.push_back({marker, argBytes});
}

/*
 * The optimizer deletes a load whose result isn't used, sinks a load into the
 * branch that uses it, deletes a store that is overwritten, and so on. All of
 * these hide a fault that the machine code can take, so that Alive2 never gets
 * to see it. Volatile keeps such an access as it is and where it is;
 * fixupOptimizedTgt() makes it an ordinary access again.
 *
 * An access that can't fault doesn't need this, and is much easier to verify
 * once it is optimized: the lifter's own register file, the function's stack
 * frame, and global variables, at offsets that are known and in bounds.
 */
void mc2llvm::protectMemoryAccesses() {
  // loads and stores of registers are direct uses of an alloca
  auto accessesRegister = [](Instruction &i) {
    return isa<AllocaInst>(getLoadStorePointerOperand(&i)->stripPointerCasts());
  };
  SmallVector<Instruction *, 32> accesses;
  for (auto &i : instructions(*liftedFn))
    if (isa<LoadInst, StoreInst>(i) && !accessesRegister(i))
      accesses.push_back(&i);
  if (accesses.empty())
    return;

  // as in clobberStackAtCalls(), promote the register file in a copy
  ValueToValueMapTy VMap;
  auto copy = CloneModule(*LiftedModule, VMap);
  auto err = llvm_util::optimize_module(*copy, "function(sroa)");
  if (!err.empty()) {
    *out << "\nERROR: promoting the register file failed: " << err << "\n\n";
    exit(-1);
  }
  auto &fn = *cast<Function>(VMap[liftedFn]);
  DominatorTree DT(fn);
  LoopInfo LI(DT);
  AssumptionCache AC(fn);
  TargetLibraryInfoImpl TLII(copy->getTargetTriple());
  TargetLibraryInfo TLI(TLII);
  ScalarEvolution SE(fn, TLI, AC, DT, LI);
  StackAddresses addresses(SE);
  auto *stack = cast<Instruction>(VMap[stackMem]);
  auto stackBlockSize = cast<ConstantInt>(stackSize)->getZExtValue();

  // is the access within size bytes of base, on every execution?
  auto inBounds = [&](const SCEV *addr, Value *base, uint64_t size,
                      uint64_t accessSize) {
    auto baseAddr = SE.getPtrToAddrExpr(SE.getSCEV(base));
    auto range = SE.getSignedRange(SE.getMinusSCEV(addr, baseAddr));
    auto *offset = range.getSingleElement();
    return offset && accessSize <= size && !offset->isNegative() &&
           offset->ule(size - accessSize);
  };

  auto cannotFault = [&](Instruction *access) {
    auto accessSize = DL.getTypeStoreSize(getLoadStoreType(access));
    if (accessSize.isScalable())
      return false;
    auto *ptr = getLoadStorePointerOperand(access);
    auto addr =
        addresses.visit(SE.getPtrToAddrExpr(SE.getSCEV(ptr)));
    if (inBounds(addr, stack, stackBlockSize, accessSize))
      return true;
    // the address may have been through an integer register, so look for
    // the global in the address computation, not just behind the pointer
    auto *gv = dyn_cast<GlobalVariable>(getUnderlyingObject(ptr));
    if (!gv)
      SCEVExprContains(addr, [&](const SCEV *s) {
        if (auto *u = dyn_cast<SCEVUnknown>(s))
          gv = dyn_cast<GlobalVariable>(u->getValue());
        return gv != nullptr;
      });
    if (!gv || (isa<StoreInst>(access) && gv->isConstant()))
      return false;
    return inBounds(addr, gv, DL.getTypeAllocSize(gv->getValueType()),
                    accessSize);
  };

  for (auto *i : accesses) {
    // SROA doesn't touch these accesses, but if it ever does, be safe
    auto *copied = dyn_cast_or_null<Instruction>(VMap.lookup(i));
    if (copied && copied->getOpcode() == i->getOpcode() &&
        cannotFault(copied))
      continue;
    if (auto *load = dyn_cast<LoadInst>(i))
      load->setVolatile(true);
    else
      cast<StoreInst>(i)->setVolatile(true);
  }
}

void mc2llvm::clobberStackAtCalls() {
  if (callStackMarkers.empty())
    return;

  // the analysis needs the register file promoted. do that to a copy, so
  // that the code we go on to optimize doesn't depend on it
  ValueToValueMapTy VMap;
  auto copy = CloneModule(*LiftedModule, VMap);
  auto err = llvm_util::optimize_module(*copy, "function(sroa)");
  if (!err.empty()) {
    *out << "\nERROR: promoting the register file failed: " << err << "\n\n";
    exit(-1);
  }
  auto &fn = *cast<Function>(VMap[liftedFn]);
  auto *stack = cast<Instruction>(VMap[stackMem]);
  auto *markerFn = cast<Function>(VMap[callStackMarker]);

  DominatorTree DT(fn);
  LoopInfo LI(DT);
  AssumptionCache AC(fn);
  TargetLibraryInfoImpl TLII(copy->getTargetTriple());
  TargetLibraryInfo TLI(TLII);
  ScalarEvolution SE(fn, TLI, AC, DT, LI);
  StackAddresses addresses(SE);
  auto base = SE.getPtrToAddrExpr(SE.getSCEV(stack));

  // an address's offset from the bottom of the stack block, if it's known
  auto offsetOf = [&](Value *v) -> optional<int64_t> {
    auto scev = SE.getSCEV(v);
    if (v->getType()->isPointerTy())
      scev = SE.getPtrToAddrExpr(scev);
    auto addr = addresses.visit(scev);
    auto range = SE.getSignedRange(SE.getMinusSCEV(addr, base));
    auto *offset = range.getSingleElement();
    if (!offset || !offset->isSignedIntN(62))
      return nullopt;
    return offset->getSExtValue();
  };

  // the first byte past what each call doesn't preserve
  struct Clobber {
    CallInst *marker;
    int64_t limit;
  };
  vector<Clobber> clobbers;
  for (auto &[marker, argBytes] : callStackMarkers) {
    auto *m = cast<CallInst>(VMap[marker]);
    // a tail call is followed only by a return, which reads no memory. (the
    // calls after the marker that aren't marked are the lifter's own)
    bool tail = isa<ReturnInst>(m->getParent()->getTerminator());
    for (auto *i = m->getNextNode(); tail && i; i = i->getNextNode())
      if (auto *call = dyn_cast<CallBase>(i);
          isa<LoadInst>(i) || (call && call->getCalledFunction() == markerFn))
        tail = false;
    if (tail)
      continue;
    auto sp = offsetOf(m->getArgOperand(0));
    if (!sp) {
      // a realigned or variable-sized frame, or a path that doesn't come
      // from the entry block
      debug() << "can't determine SP at a call, so the stack below it isn't "
                 "clobbered\n";
      continue;
    }
    if (*sp + (int64_t)argBytes > 0)
      clobbers.push_back({marker, *sp + (int64_t)argBytes});
  }

  // which stack bytes does the function read and write?
  Ranges reads, writes;
  auto access = [&](Ranges &rs, Value *ptr, optional<uint64_t> size) {
    auto off = offsetOf(ptr);
    if (!off)
      rs.push_back({wholeStart, wholeEnd});
    else
      rs.push_back({*off, size ? *off + (int64_t)*size : wholeEnd});
  };
  auto sizeOf = [&](Type *ty) -> optional<uint64_t> {
    auto size = DL.getTypeStoreSize(ty);
    if (size.isScalable())
      return nullopt;
    return size.getFixedValue();
  };

  if (!clobbers.empty()) {
    // follow the stack's address through the function
    SmallPtrSet<Value *, 32> derived;
    SmallVector<Value *, 32> worklist{stack};
    bool escaped = false;
    while (!worklist.empty()) {
      auto *v = worklist.pop_back_val();
      if (!derived.insert(v).second)
        continue;
      for (auto *user : v->users()) {
        if (auto *store = dyn_cast<StoreInst>(user)) {
          if (store->getValueOperand() == v)
            escaped = true;
        } else if (auto *call = dyn_cast<CallBase>(user)) {
          // a callee can return an address it was passed, or store it
          if (call->getCalledFunction() != markerFn) {
            escaped |= !isa<MemIntrinsic>(call);
            if (!call->getType()->isVoidTy())
              worklist.push_back(call);
          }
        } else if (!isa<LoadInst>(user) && !isa<ICmpInst>(user)) {
          worklist.push_back(user);
        }
      }
    }
    // once the address is in memory, any pointer of unknown origin may be a
    // copy of it
    auto mayBeStack = [&](Value *ptr) {
      if (derived.contains(ptr))
        return true;
      auto *obj = getUnderlyingObject(ptr);
      return escaped && !isa<Argument>(obj) && !isa<Constant>(obj) &&
             !isa<AllocaInst>(obj);
    };
    for (auto &i : instructions(fn)) {
      if (auto *load = dyn_cast<LoadInst>(&i)) {
        if (mayBeStack(load->getPointerOperand()))
          access(reads, load->getPointerOperand(), sizeOf(load->getType()));
      } else if (auto *store = dyn_cast<StoreInst>(&i)) {
        if (mayBeStack(store->getPointerOperand()))
          access(writes, store->getPointerOperand(),
                 sizeOf(store->getValueOperand()->getType()));
      } else if (auto *call = dyn_cast<CallBase>(&i);
                 call && call->getCalledFunction() != markerFn) {
        optional<uint64_t> size;
        if (auto *mem = dyn_cast<MemIntrinsic>(call))
          if (auto *len = dyn_cast<ConstantInt>(mem->getLength());
              len && len->getValue().isIntN(32))
            size = len->getZExtValue();
        for (auto &arg : call->args()) {
          if (!arg->getType()->isPointerTy() || !mayBeStack(arg))
            continue;
          access(reads, arg, size);
          access(writes, arg, size);
        }
      }
    }
    normalize(reads);
    normalize(writes);
  }

  for (auto &[marker, limit] : clobbers) {
    auto store = [&, marker = marker](int64_t off, unsigned bytes) {
      auto *val = createUnknownInt(8 * bytes);
      val->moveBefore(marker->getIterator());
      IRBuilder<> B(marker);
      auto *ptr = B.CreatePtrAdd(stackMem, B.getInt64(off));
      B.CreateAlignedStore(val, ptr, Align(1));
    };
    for (auto &[lo, hi] : intersect(reads, writes, limit)) {
      debug() << "a call clobbers stack bytes " << lo << " to " << hi << "\n";
      for (auto off = lo; off < hi;) {
        unsigned bytes = 8;
        while (off % bytes != 0 || off + bytes > hi)
          bytes /= 2;
        store(off, bytes);
        off += bytes;
      }
    }
  }

  for (auto &[marker, argBytes] : callStackMarkers) {
    auto *sp = cast<Instruction>(marker->getArgOperand(0));
    marker->eraseFromParent();
    sp->eraseFromParent();
  }
  callStackMarkers.clear();
  callStackMarker->eraseFromParent();
  callStackMarker = nullptr;
}
