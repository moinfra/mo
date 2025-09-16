// mem2reg_pass.h - Modern Pass wrapper for Memory-to-Register promotion
#pragma once

#include "../pass.h"
#include "mem2reg.h"

namespace analysis {

/**
 * Modern Pass wrapper for Memory-to-Register promotion
 * 
 * This pass promotes memory references to register references using the existing
 * Mem2RegPass implementation, but integrates with the modern Pass system.
 * 
 * Dependencies: DominatorTree, DominanceFrontier (automatically handled by legacy implementation)
 */
class ModernMem2RegPass : public FunctionPass {
public:
    ModernMem2RegPass() = default;
    
    /**
     * Run the mem2reg transformation on the function
     * Returns true if any changes were made
     */
    bool run(Function& F, FunctionAnalysisManager& FAM) override;
    
    /**
     * Get statistics from the last run (for debugging/profiling)
     */
    struct Stats {
        size_t num_allocas_promoted = 0;
        size_t num_loads_eliminated = 0;
        size_t num_stores_eliminated = 0;
        size_t num_phis_inserted = 0;
    };
    
    const Stats& getLastStats() const { return last_stats_; }

private:
    Stats last_stats_;
};

} // namespace analysis