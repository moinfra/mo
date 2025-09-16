// mem2reg_pass.cc - Implementation of modern Mem2Reg pass wrapper
#include "mem2reg_pass.h"
#include "../ir.h"

namespace analysis {

bool ModernMem2RegPass::run(Function& F, FunctionAnalysisManager& FAM) {
    // Create the legacy Mem2RegPass instance
    analysis::Mem2RegPass legacy_pass(F);
    
    // Run the legacy transformation
    bool changed = legacy_pass.run();
    
    // Copy statistics for debugging/profiling
    const auto& legacy_stats = legacy_pass.getStats();
    last_stats_.num_allocas_promoted = legacy_stats.num_allocas_promoted;
    last_stats_.num_loads_eliminated = legacy_stats.num_loads_eliminated;
    last_stats_.num_stores_eliminated = legacy_stats.num_stores_eliminated;
    last_stats_.num_phis_inserted = legacy_stats.num_phis_inserted;
    
    return changed;
}

} // namespace analysis