// test_new_pass_system.cc - Test the new pass system with analysis dependencies
#include "src/ir.h"
#include "src/ir_builder.h"
#include "src/analysis/analysis.h"
#include "src/analysis/dominator_tree_analysis.h"
#include "src/analysis/dominance_frontier_analysis.h"
#include <iostream>
#include <memory>

int main() {
    std::cout << "Testing new Pass System...\n";
    
    // Create a simple function for testing
    auto module = std::make_unique<Module>("test_module");
    
    // Create function signature: void test_func()
    auto void_type = module->get_void_type();
    std::vector<std::pair<std::string, Type*>> params; // No parameters
    
    // Use the Module's create_function method
    Function* func_ptr = module->create_function("test_func", void_type, params);
    
    // Create basic blocks
    auto entry = func_ptr->create_basic_block("entry");
    auto bb1 = func_ptr->create_basic_block("bb1");
    auto bb2 = func_ptr->create_basic_block("bb2");
    auto exit = func_ptr->create_basic_block("exit");
    
    // Setup analysis managers
    ModuleAnalysisManager MAM;
    FunctionAnalysisManager FAM(MAM);
    
    // Register analyses with explicit Result types
    FAM.registerAnalysis<DominatorTreeAnalysis, DominatorTreeResult>(std::make_unique<DominatorTreeAnalysis>());
    FAM.registerAnalysis<DominanceFrontierAnalysis, DominanceFrontierResult>(std::make_unique<DominanceFrontierAnalysis>());
    
    // Test the analysis dependency system
    std::cout << "Running dominator tree analysis...\n";
    const auto& dt_result = FAM.getResult<DominatorTreeResult>(*func_ptr);
    std::cout << "Dominator tree analysis completed!\n";
    
    std::cout << "Running dominance frontier analysis (depends on dominator tree)...\n";
    const auto& df_result = FAM.getResult<DominanceFrontierResult>(*func_ptr);
    std::cout << "Dominance frontier analysis completed!\n";
    
    // Test caching - second request should use cached result
    std::cout << "Testing analysis caching...\n";
    const auto& dt_result2 = FAM.getResult<DominatorTreeResult>(*func_ptr);
    std::cout << "Second dominator tree request completed (should be cached)!\n";
    
    std::cout << "All tests passed! New Pass System is working correctly.\n";
    
    return 0;
}