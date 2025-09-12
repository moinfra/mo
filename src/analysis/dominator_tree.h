#pragma once

#include "../ir.h"
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <memory>

namespace analysis {

/**
 * Dominator Tree Analysis Pass
 * 
 * A BasicBlock A dominates BasicBlock B if every path from the entry 
 * to B must go through A. This class computes the dominator tree
 * for all basic blocks in a function using the Lengauer-Tarjan algorithm.
 */
class DominatorTree {
public:
    explicit DominatorTree(Function& function);
    
    // Query methods
    
    /**
     * Returns true if A dominates B
     * A dominates B if all paths from entry to B go through A
     */
    bool dominates(BasicBlock* A, BasicBlock* B) const;
    
    /**
     * Returns the immediate dominator of the given basic block
     * Returns nullptr for the entry block
     */
    BasicBlock* getImmediateDominator(BasicBlock* bb) const;
    
    /**
     * Returns all blocks that the given block dominates
     */
    std::vector<BasicBlock*> getDominatedBlocks(BasicBlock* bb) const;
    
    /**
     * Returns the entry block of the function
     */
    BasicBlock* getEntryBlock() const { return entry_block_; }
    
    /**
     * Get the dominator tree in textual form for debugging
     */
    std::string toString() const;
    
    /**
     * Verify the correctness of the dominator tree
     */
    bool verify() const;

private:
    Function* function_;
    BasicBlock* entry_block_;
    
    // Immediate dominators: idom[B] = immediate dominator of B
    std::unordered_map<BasicBlock*, BasicBlock*> idom_;
    
    // Dominator sets: dom_set[B] = all blocks that dominate B
    std::unordered_map<BasicBlock*, std::unordered_set<BasicBlock*>> dom_set_;
    
    // Build the dominator tree using iterative algorithm
    void computeDominators();
    
    // Helper: compute reverse post-order traversal
    void computeRPO(std::vector<BasicBlock*>& rpo) const;
    void dfsRPO(BasicBlock* bb, std::unordered_set<BasicBlock*>& visited, 
                std::vector<BasicBlock*>& rpo) const;
    
    // Helper: intersect two nodes in the dominator tree  
    BasicBlock* intersect(BasicBlock* finger1, BasicBlock* finger2,
                          const std::unordered_map<BasicBlock*, int>& rpo_number) const;
    
    // Helper: build dominator sets from immediate dominators
    void buildDominatorSets();
};

} // namespace analysis