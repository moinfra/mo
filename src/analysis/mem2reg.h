#pragma once

#include "../ir.h"
#include "../ir_builder.h"
#include "dominator_tree.h"
#include "dominance_frontier.h"
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <stack>
#include <memory>

namespace analysis {

/**
 * Memory-to-Register Promotion Pass (Mem2Reg)
 * 
 * This pass promotes memory references to register references by:
 * 1. Identifying promotable allocas (single-type, non-address-taken)
 * 2. Inserting PHI nodes at dominance frontier points
 * 3. Renaming variables using dominator tree traversal with value stacks
 * 4. Cleaning up the promoted allocas, loads, and stores
 * 
 * This converts the IR from memory-based form to Static Single Assignment (SSA) form.
 */
class Mem2RegPass {
public:
    explicit Mem2RegPass(Function& function);
    
    /**
     * Run the mem2reg transformation on the function
     * Returns true if any changes were made
     */
    bool run();
    
    /**
     * Get statistics about the transformation
     */
    struct Stats {
        size_t num_allocas_promoted = 0;
        size_t num_loads_eliminated = 0;
        size_t num_stores_eliminated = 0;
        size_t num_phis_inserted = 0;
    };
    
    const Stats& getStats() const { return stats_; }

private:
    Function* function_;
    std::unique_ptr<DominatorTree> dom_tree_;
    std::unique_ptr<DominanceFrontier> dom_frontier_;
    IRBuilder builder_;
    
    Stats stats_;
    
    // Set of promotable allocas
    std::unordered_set<AllocaInst*> promotable_allocas_;
    
    // Map from alloca to all its loads
    std::unordered_map<AllocaInst*, std::vector<LoadInst*>> alloca_loads_;
    
    // Map from alloca to all its stores
    std::unordered_map<AllocaInst*, std::vector<StoreInst*>> alloca_stores_;
    
    // Map from (alloca, basic block) -> PHI node inserted for that alloca in that block
    std::unordered_map<AllocaInst*, std::unordered_map<BasicBlock*, PhiInst*>> alloca_phi_map_;
    
    // For variable renaming: map from alloca to its current value stack
    std::unordered_map<AllocaInst*, std::stack<Value*>> value_stacks_;
    
    // Instructions to be deleted after transformation
    std::vector<Instruction*> to_delete_;
    
    // Step 0: Analyze allocas to determine which ones are promotable
    void analyzeAllocas();
    
    // Helper: Check if an alloca is promotable
    bool isPromotableAlloca(AllocaInst* alloca);
    
    // Step 1: Insert PHI nodes using dominance frontier
    void insertPhiNodes();
    
    // Step 2: Rename variables using dominator tree traversal
    void renameVariables();
    
    // Helper: Rename variables in a basic block and recursively process dominated blocks
    void renameInBlock(BasicBlock* block);
    
    // Step 3: Clean up promoted instructions
    void cleanup();
    
    // Helper: Get or create the current value for an alloca
    Value* getCurrentValue(AllocaInst* alloca);
    
    // Helper: Set the current value for an alloca
    void setCurrentValue(AllocaInst* alloca, Value* value);
};

} // namespace analysis