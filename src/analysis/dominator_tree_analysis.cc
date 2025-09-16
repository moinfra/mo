// dominator_tree_analysis.cc - Implementation of modern dominator tree analysis
#include "dominator_tree_analysis.h"
#include "../ir.h"

std::unique_ptr<AnalysisResult> DominatorTreeAnalysis::run(const Function& F, 
                                                          FunctionAnalysisManager& FAM) {
    // Create a non-const reference to the function for the legacy DominatorTree constructor
    // This is safe because DominatorTree only reads the function structure
    Function& non_const_F = const_cast<Function&>(F);
    
    // Create the legacy dominator tree
    auto dt = std::make_unique<analysis::DominatorTree>(non_const_F);
    
    // Wrap it in the modern result type
    return std::make_unique<DominatorTreeResult>(std::move(dt));
}