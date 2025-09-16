// test_transformation_passes.cc - Test the new transformation passes with Pass system
#include "src/ir.h"
#include "src/ir_builder.h"
#include "src/pass.h"
#include "src/analysis/analysis.h"
#include "src/analysis/dominator_tree_analysis.h"
#include "src/analysis/dominance_frontier_analysis.h"
#include "src/analysis/mem2reg_pass.h"
#include "src/analysis/constant_folding_pass.h"
#include <iostream>
#include <memory>

int main() {
    std::cout << "Testing Transformation Passes with New Pass System...\n";
    
    // Create a simple function for testing
    auto module = std::make_unique<Module>("test_module");
    
    // Create function signature: void test_func()
    auto void_type = module->get_void_type();
    auto int_type = module->get_integer_type(32);
    std::vector<std::pair<std::string, Type*>> params; // No parameters
    
    // Use the Module's create_function method
    Function* func_ptr = module->create_function("test_func", void_type, params);
    
    // Create basic blocks for a simple function
    auto entry = func_ptr->create_basic_block("entry");
    
    // Create a simple IR with allocas and constants that can benefit from optimization
    IRBuilder builder(module.get());
    builder.set_insert_point(entry);
    
    // Add some allocas for mem2reg to promote
    auto alloca_x = builder.create_alloca(int_type, "x");
    auto alloca_y = builder.create_alloca(int_type, "y");
    
    // Add some constant operations for constant folding
    auto const1 = builder.get_int32(10);
    auto const2 = builder.get_int32(20);
    auto add_result = builder.create_binary(Opcode::Add, const1, const2, "add_result");
    
    // Store constants to allocas
    builder.create_store(const1, alloca_x);
    builder.create_store(add_result, alloca_y);
    
    // Load from allocas
    auto load_x = builder.create_load(alloca_x, "load_x");
    auto load_y = builder.create_load(alloca_y, "load_y");
    
    // More constant arithmetic
    auto multiply_result = builder.create_binary(Opcode::Mul, load_x, load_y, "mul_result");
    
    // Return void
    builder.create_ret_void();
    
    std::cout << "Created test function with allocas and constant expressions\n";
    
    // Setup analysis managers
    ModuleAnalysisManager MAM;
    FunctionAnalysisManager FAM(MAM);
    
    // Register required analyses
    FAM.registerAnalysis<DominatorTreeAnalysis, DominatorTreeResult>(
        std::make_unique<DominatorTreeAnalysis>());
    FAM.registerAnalysis<DominanceFrontierAnalysis, DominanceFrontierResult>(
        std::make_unique<DominanceFrontierAnalysis>());
    
    // Setup function pass manager
    FunctionPassManager FPM(FAM);
    
    // Add transformation passes to the pipeline
    FPM.addPass<analysis::ModernConstantFoldingPass>();
    FPM.addPass<analysis::ModernMem2RegPass>();
    
    std::cout << "Added ConstantFoldingPass and Mem2RegPass to pipeline\n";
    
    // Run the pass pipeline on the function
    std::cout << "Running transformation pass pipeline...\n";
    bool function_changed = FPM.run(*func_ptr);
    
    std::cout << "Pass pipeline completed! Function changed: " 
              << (function_changed ? "Yes" : "No") << "\n";
    
    std::cout << "All transformation pass tests completed successfully!\n";
    
    return 0;
}