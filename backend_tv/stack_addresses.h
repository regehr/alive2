#pragma once

#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/Analysis/ScalarEvolution.h"
#include "llvm/Analysis/ScalarEvolutionExpressions.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Operator.h"

namespace lifter {

// SCEV deliberately leaves ptrtoint/inttoptr opaque. For offsets from the
// stack we only need address bits, on our integral 64-bit targets. Interpret
// those casts in the analysis without changing the lifted IR's provenance.
class StackAddresses : public llvm::SCEVRewriteVisitor<StackAddresses> {
  llvm::SmallPtrSet<const llvm::SCEV *, 16> active;

public:
  using SCEVRewriteVisitor::SCEVRewriteVisitor;

  llvm::SCEVUse visit(llvm::SCEVUse s) {
    if (!active.insert(s).second)
      return s;
    auto result = SCEVRewriteVisitor::visit(s);
    active.erase(s);
    return result;
  }

  llvm::SCEVUse visitUnknown(llvm::SCEVUseT<const llvm::SCEVUnknown *> s) {
    if (auto *cast = llvm::dyn_cast<llvm::PtrToIntOperator>(s->getValue());
        cast && cast->getType()->isIntegerTy(64))
      return visit(SE.getPtrToAddrExpr(SE.getSCEV(cast->getOperand(0))));
    return s;
  }

  llvm::SCEVUse
  visitPtrToAddrExpr(llvm::SCEVUseT<const llvm::SCEVPtrToAddrExpr *> s) {
    if (auto *unknown = llvm::dyn_cast<llvm::SCEVUnknown>(s->getOperand()))
      if (auto *cast = llvm::dyn_cast<llvm::IntToPtrInst>(unknown->getValue());
          cast && cast->getOperand(0)->getType()->isIntegerTy(64))
        return visit(SE.getSCEV(cast->getOperand(0)));
    return SCEVRewriteVisitor::visitPtrToAddrExpr(s);
  }
};

} // namespace lifter
