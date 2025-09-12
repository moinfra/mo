#pragma once

#include "../ir.h"
#include "dominator_tree.h"
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <memory>

namespace analysis {

/**
 * Dominance Frontier Analysis Pass
 * 
 * The dominance frontier of a node X is the set of all nodes Y such that:
 * 1. X dominates a predecessor of Y, but
 * 2. X does not strictly dominate Y
 * 
 * This is crucial for SSA construction - PHI nodes need to be inserted
 * at the dominance frontier of nodes where variables are defined.
 */
class DominanceFrontier {
public:
    explicit DominanceFrontier(Function& function, DominatorTree& dom_tree);
    
    // Query methods
    
    /**
     * Returns the dominance frontier set for the given basic block
     */
    const std::unordered_set<BasicBlock*>& getDominanceFrontier(BasicBlock* bb) const;
    
    /**
     * Returns true if Y is in the dominance frontier of X
     */
    bool isInDominanceFrontier(BasicBlock* X, BasicBlock* Y) const;
    
    /**
     * Get the dominance frontier in textual form for debugging
     */
    std::string toString() const;
    
    /**
     * Verify the correctness of the dominance frontier computation
     */
    bool verify() const;

private:
    Function* function_;
    DominatorTree* dom_tree_;
    
    // Dominance frontier sets: df_[X] = dominance frontier of X
    std::unordered_map<BasicBlock*, std::unordered_set<BasicBlock*>> df_;
    
    // Empty set for blocks not found
    static const std::unordered_set<BasicBlock*> empty_set_;
    
    // Compute dominance frontiers using the standard algorithm
    void computeDominanceFrontiers();
    
    // Helper: compute local dominance frontier (successors not strictly dominated)
    void computeLocalDF();
    
    // Helper: compute up dominance frontier (propagate from dominated nodes)
    void computeUpDF();
};

} // namespace analysis