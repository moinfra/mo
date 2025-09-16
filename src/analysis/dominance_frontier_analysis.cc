// dominance_frontier_analysis.cc - Implementation of modern dominance frontier analysis
#include "dominance_frontier_analysis.h"
#include "../ir.h"

std::unique_ptr<AnalysisResult> DominanceFrontierAnalysis::run(const Function& F, 
                                                              FunctionAnalysisManager& FAM) {
    // Request the dominator tree result from the analysis manager
    // This demonstrates the explicit dependency management of the new pass system
    const auto& dt_result = FAM.getResult<DominatorTreeResult>(F);
    
    // Get the underlying dominator tree
    analysis::DominatorTree* dom_tree = dt_result.get();
    
    // Create a non-const reference to the function for the legacy DominanceFrontier constructor
    Function& non_const_F = const_cast<Function&>(F);
    
    // Create the legacy dominance frontier using the dominator tree
    auto df = std::make_unique<analysis::DominanceFrontier>(non_const_F, *dom_tree);
    
    // Wrap it in the modern result type
    return std::make_unique<DominanceFrontierResult>(std::move(df));
}