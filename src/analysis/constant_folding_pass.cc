// constant_folding_pass.cc - Implementation of modern ConstantFolding pass wrapper
#include "constant_folding_pass.h"
#include "../ir.h"

namespace analysis {

bool ModernConstantFoldingPass::run(Function& F, FunctionAnalysisManager& FAM) {
    // Create the legacy ConstantFoldingPass instance
    analysis::ConstantFoldingPass legacy_pass(F);
    
    // Run the legacy transformation
    bool changed = legacy_pass.run();
    
    // Copy statistics for debugging/profiling
    const auto& legacy_stats = legacy_pass.getStats();
    last_stats_.num_binary_ops_folded = legacy_stats.num_binary_ops_folded;
    last_stats_.num_unary_ops_folded = legacy_stats.num_unary_ops_folded;
    last_stats_.num_cast_ops_folded = legacy_stats.num_cast_ops_folded;
    last_stats_.num_constants_created = legacy_stats.num_constants_created;
    
    return changed;
}

} // namespace analysis