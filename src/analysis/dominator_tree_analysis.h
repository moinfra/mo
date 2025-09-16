// dominator_tree_analysis.h - Modern Pass System Dominator Tree Analysis
#pragma once

#include "analysis.h"
#include "dominator_tree.h"
#include <memory>

// Forward declaration
class Function;

//===----------------------------------------------------------------------===//
// Dominator Tree Analysis Result
//===----------------------------------------------------------------------===//

/// Result wrapper for dominator tree analysis in the modern pass system
class DominatorTreeResult : public AnalysisResult {
private:
    std::unique_ptr<analysis::DominatorTree> dominator_tree_;

public:
    explicit DominatorTreeResult(std::unique_ptr<analysis::DominatorTree> dt) 
        : dominator_tree_(std::move(dt)) {}
    
    /// Get reference to the underlying dominator tree
    const analysis::DominatorTree& getDominatorTree() const {
        return *dominator_tree_;
    }
    
    /// Get pointer to the underlying dominator tree (for legacy compatibility)
    analysis::DominatorTree* get() const {
        return dominator_tree_.get();
    }
    
    /// Convenience methods that delegate to the underlying dominator tree
    bool dominates(BasicBlock* A, BasicBlock* B) const {
        return dominator_tree_->dominates(A, B);
    }
    
    BasicBlock* getImmediateDominator(BasicBlock* bb) const {
        return dominator_tree_->getImmediateDominator(bb);
    }
    
    std::vector<BasicBlock*> getDominatedBlocks(BasicBlock* bb) const {
        return dominator_tree_->getDominatedBlocks(bb);
    }
    
    BasicBlock* getEntryBlock() const {
        return dominator_tree_->getEntryBlock();
    }
};

//===----------------------------------------------------------------------===//
// Dominator Tree Analysis Pass
//===----------------------------------------------------------------------===//

/// Modern pass system analysis for computing dominator trees
class DominatorTreeAnalysis : public FunctionAnalysis {
public:
    DominatorTreeAnalysis() = default;
    
    /// Run dominator tree analysis on the given function
    std::unique_ptr<AnalysisResult> run(const Function& F, 
                                       FunctionAnalysisManager& FAM) override;
};