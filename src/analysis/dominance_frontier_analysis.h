// dominance_frontier_analysis.h - Modern Pass System Dominance Frontier Analysis
#pragma once

#include "analysis.h"
#include "dominator_tree_analysis.h"
#include "dominance_frontier.h"
#include <memory>
#include <unordered_set>

// Forward declaration
class Function;
class BasicBlock;

//===----------------------------------------------------------------------===//
// Dominance Frontier Analysis Result
//===----------------------------------------------------------------------===//

/// Result wrapper for dominance frontier analysis in the modern pass system
class DominanceFrontierResult : public AnalysisResult {
private:
    std::unique_ptr<analysis::DominanceFrontier> dominance_frontier_;

public:
    explicit DominanceFrontierResult(std::unique_ptr<analysis::DominanceFrontier> df) 
        : dominance_frontier_(std::move(df)) {}
    
    /// Get reference to the underlying dominance frontier
    const analysis::DominanceFrontier& getDominanceFrontier() const {
        return *dominance_frontier_;
    }
    
    /// Get pointer to the underlying dominance frontier (for legacy compatibility)
    analysis::DominanceFrontier* get() const {
        return dominance_frontier_.get();
    }
    
    /// Convenience methods that delegate to the underlying dominance frontier
    const std::unordered_set<BasicBlock*>& getDominanceFrontier(BasicBlock* bb) const {
        return dominance_frontier_->getDominanceFrontier(bb);
    }
    
    bool isInDominanceFrontier(BasicBlock* X, BasicBlock* Y) const {
        return dominance_frontier_->isInDominanceFrontier(X, Y);
    }
};

//===----------------------------------------------------------------------===//
// Dominance Frontier Analysis Pass
//===----------------------------------------------------------------------===//

/// Modern pass system analysis for computing dominance frontiers
class DominanceFrontierAnalysis : public FunctionAnalysis {
public:
    DominanceFrontierAnalysis() = default;
    
    /// Run dominance frontier analysis on the given function
    /// This analysis depends on DominatorTreeResult
    std::unique_ptr<AnalysisResult> run(const Function& F, 
                                       FunctionAnalysisManager& FAM) override;
};