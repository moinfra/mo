// pass.cc - Modern Pass System Implementation
#include "pass.h"
#include "ir.h"

//===----------------------------------------------------------------------===//
// ModulePassManager Implementation
//===----------------------------------------------------------------------===//

bool ModulePassManager::FunctionPassManagerWrapper::run(Module& M, ModuleAnalysisManager& MAM) {
    bool modified = false;
    
    // Run the function pass manager on each function in the module
    for (auto& function : M.functions()) {
        if (function && !function->basic_blocks().empty()) {
            bool function_modified = fpm_->run(*function);
            if (function_modified) {
                modified = true;
            }
        }
    }
    
    return modified;
}

//===----------------------------------------------------------------------===//
// Pipeline Construction Helpers
//===----------------------------------------------------------------------===//

std::unique_ptr<ModulePassManager> createBasicOptimizationPipeline(
    ModuleAnalysisManager& MAM, FunctionAnalysisManager& FAM) {
    
    auto MPM = std::make_unique<ModulePassManager>(MAM);
    
    // Create function-level optimization pipeline
    auto FPM = createBasicFunctionPipeline(FAM);
    
    // Add function passes to module pipeline
    MPM->add(std::move(FPM));
    
    return MPM;
}

std::unique_ptr<FunctionPassManager> createBasicFunctionPipeline(
    FunctionAnalysisManager& FAM) {
    
    auto FPM = std::make_unique<FunctionPassManager>(FAM);
    
    // Note: Actual passes will be added in later steps when we refactor
    // existing passes like ConstantFoldingPass and Mem2RegPass
    
    return FPM;
}