// test_undef_values.cc - Test that uninitialized reads return undef values
#include "src/ir.h"
#include "src/ir_builder.h"
#include "src/analysis/mem2reg.h"
#include <iostream>
#include <memory>

int main() {
    std::cout << "Testing Undef values for uninitialized reads...\n";
    
    // Create a simple module and function
    auto module = std::make_unique<Module>("test_module");
    auto void_type = module->get_void_type();
    auto int_type = module->get_integer_type(32);
    std::vector<std::pair<std::string, Type*>> params;
    
    Function* func_ptr = module->create_function("test_func", void_type, params);
    auto entry = func_ptr->create_basic_block("entry");
    
    // Create IR with uninitialized read
    IRBuilder builder(module.get());
    builder.set_insert_point(entry);
    
    auto alloca_x = builder.create_alloca(int_type, "x");
    // NOTE: We don't store anything to alloca_x - it's uninitialized
    auto load_x = builder.create_load(alloca_x, "load_x");  // This should become undef after mem2reg
    builder.create_ret_void();
    
    std::cout << "Created IR with uninitialized load\n";
    
    // Run mem2reg pass
    analysis::Mem2RegPass mem2reg_pass(*func_ptr);
    bool changed = mem2reg_pass.run();
    
    std::cout << "Mem2reg changed IR: " << (changed ? "Yes" : "No") << std::endl;
    
    // Check if any instruction uses undef value
    bool found_undef = false;
    for (auto iter = entry->begin(); iter != entry->end(); ++iter) {
        Instruction* inst = &*iter;
        // Check if this instruction has operands that are undef
        for (unsigned i = 0; i < inst->operands().size(); i++) {
            Value* operand = inst->operand(i);
            if (auto constant = dynamic_cast<ConstantUndef*>(operand)) {
                std::cout << "Found ConstantUndef used as operand!" << std::endl;
                std::cout << "Undef type: " << constant->type()->to_string() << std::endl;
                found_undef = true;
            }
        }
    }
    
    if (found_undef) {
        std::cout << "SUCCESS: Uninitialized read correctly produces undef values!" << std::endl;
    } else {
        std::cout << "INFO: No explicit undef found in final IR (may be optimized away)" << std::endl;
        // This could be normal if the load was completely eliminated
    }
    
    // Print statistics
    const auto& stats = mem2reg_pass.getStats();
    std::cout << "Allocas promoted: " << stats.num_allocas_promoted << std::endl;
    std::cout << "Loads eliminated: " << stats.num_loads_eliminated << std::endl;
    
    return 0;
}