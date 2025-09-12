#include "ir.h"
#include "ir_builder.h"
#include "analysis/mem2reg.h"
#include <iostream>

using namespace analysis;

int main() {
    try {
        std::cout << "Creating simple test...\n";
        
        auto module = std::make_unique<Module>("test_module");
        Type* int_type = module->get_integer_type(32);
        
        std::cout << "Module and type created\n";
        
        // Create simple function: int test() { return 42; }
        ParamList params;
        std::vector<Type*> param_types;
        auto func_type = module->get_function_type(int_type, param_types);
        auto function = std::make_unique<Function>("test", module.get(), int_type, params);
        
        std::cout << "Function created\n";
        
        IRBuilder builder(module.get());
        auto entry = function->create_basic_block("entry");
        
        std::cout << "Basic block created\n";
        
        builder.set_insert_point(entry);
        Value* ret_val = builder.get_int32(42);
        builder.create_ret(ret_val);
        
        std::cout << "IR built successfully\n";
        
        // Test Mem2Reg pass
        Mem2RegPass mem2reg_pass(*function);
        std::cout << "Mem2RegPass created\n";
        
        bool changed = mem2reg_pass.run();
        std::cout << "Mem2RegPass ran successfully, changed: " << changed << "\n";
        
        const auto& stats = mem2reg_pass.getStats();
        std::cout << "Stats: " << stats.num_allocas_promoted << " allocas promoted\n";
        
        std::cout << "✓ Simple test passed!\n";
        return 0;
    } catch (const std::exception& e) {
        std::cerr << "Test failed with exception: " << e.what() << std::endl;
        return 1;
    } catch (...) {
        std::cerr << "Test failed with unknown exception\n";
        return 1;
    }
}