// test_instruction_deletion.cc - Test that IR instruction deletion actually works
#include "src/ir.h"
#include "src/ir_builder.h"
#include "src/analysis/mem2reg.h"
#include <iostream>
#include <memory>

int main() {
    std::cout << "Testing IR instruction deletion mechanism...\n";
    
    // Create a simple module and function
    auto module = std::make_unique<Module>("test_module");
    auto void_type = module->get_void_type();
    auto int_type = module->get_integer_type(32);
    std::vector<std::pair<std::string, Type*>> params;
    
    Function* func_ptr = module->create_function("test_func", void_type, params);
    auto entry = func_ptr->create_basic_block("entry");
    
    // Create IR with allocas that can be promoted
    IRBuilder builder(module.get());
    builder.set_insert_point(entry);
    
    auto alloca_x = builder.create_alloca(int_type, "x");
    auto const_10 = builder.get_int32(10);
    builder.create_store(const_10, alloca_x);
    auto load_x = builder.create_load(alloca_x, "load_x");
    builder.create_ret_void();
    
    // Count instructions before mem2reg
    int instruction_count_before = 0;
    for (auto iter = entry->begin(); iter != entry->end(); ++iter) {
        instruction_count_before++;
    }
    
    std::cout << "Instructions before mem2reg: " << instruction_count_before << std::endl;
    
    // Run mem2reg pass
    analysis::Mem2RegPass mem2reg_pass(*func_ptr);
    bool changed = mem2reg_pass.run();
    
    std::cout << "Mem2reg changed IR: " << (changed ? "Yes" : "No") << std::endl;
    
    // Count instructions after mem2reg
    int instruction_count_after = 0;
    for (auto iter = entry->begin(); iter != entry->end(); ++iter) {
        instruction_count_after++;
    }
    
    std::cout << "Instructions after mem2reg: " << instruction_count_after << std::endl;
    
    // Print statistics
    const auto& stats = mem2reg_pass.getStats();
    std::cout << "Allocas promoted: " << stats.num_allocas_promoted << std::endl;
    std::cout << "Loads eliminated: " << stats.num_loads_eliminated << std::endl;
    std::cout << "Stores eliminated: " << stats.num_stores_eliminated << std::endl;
    
    if (instruction_count_after < instruction_count_before) {
        std::cout << "SUCCESS: Instructions were actually deleted!" << std::endl;
        std::cout << "Deleted " << (instruction_count_before - instruction_count_after) << " instructions" << std::endl;
    } else {
        std::cout << "FAILURE: Instructions were not deleted properly" << std::endl;
        return 1;
    }
    
    return 0;
}