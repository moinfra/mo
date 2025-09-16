// constant_folding_pass.h - Modern Pass wrapper for Constant Folding optimization
#pragma once

#include "../pass.h"
#include "constant_folding.h"

namespace analysis {

/**
 * Modern Pass wrapper for Constant Folding optimization
 * 
 * This pass performs compile-time evaluation of constant expressions using the
 * existing ConstantFoldingPass implementation, but integrates with the modern Pass system.
 * 
 * Dependencies: None (this is a local optimization)
 */
class ModernConstantFoldingPass : public FunctionPass {
public:
    ModernConstantFoldingPass() = default;
    
    /**
     * Run the constant folding transformation on the function
     * Returns true if any changes were made
     */
    bool run(Function& F, FunctionAnalysisManager& FAM) override;
    
    /**
     * Get statistics from the last run (for debugging/profiling)
     */
    struct Stats {
        size_t num_binary_ops_folded = 0;
        size_t num_unary_ops_folded = 0;
        size_t num_cast_ops_folded = 0;
        size_t num_constants_created = 0;
    };
    
    const Stats& getLastStats() const { return last_stats_; }

private:
    Stats last_stats_;
};

} // namespace analysis