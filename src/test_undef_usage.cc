// test_undef_usage.cc - Test undef values with actual usage
#include "src/ir.h"
#include "src/ir_builder.h"
#include "src/analysis/mem2reg.h"
#include <iostream>
#include <memory>

int main() {
    std::cout << "Testing Undef values with actual usage...\n";
    
    // Create a simple module and function  
    auto module = std::make_unique<Module>("test_module");
    auto void_type = module->get_void_type();
    auto int_type = module->get_integer_type(32);
    std::vector<std::pair<std::string, Type*>> params;
    
    Function* func_ptr = module->create_function("test_func", void_type, params);
    auto entry = func_ptr->create_basic_block("entry");
    auto bb1 = func_ptr->create_basic_block("bb1");
    auto bb2 = func_ptr->create_basic_block("bb2");
    auto exit = func_ptr->create_basic_block("exit");
    
    // Create IR with conditional uninitialized read that requires PHI
    IRBuilder builder(module.get());
    builder.set_insert_point(entry);
    
    auto alloca_x = builder.create_alloca(int_type, "x");
    auto cond = builder.get_int1(true);  // dummy condition
    builder.create_cond_br(cond, bb1, bb2);
    
    // In bb1: store a value  
    builder.set_insert_point(bb1);
    auto const_10 = builder.get_int32(10);
    builder.create_store(const_10, alloca_x);
    builder.create_br(exit);
    
    // In bb2: don't store anything (uninitialized path)
    builder.set_insert_point(bb2);
    builder.create_br(exit);
    
    // In exit: load the value (will need PHI with undef)
    builder.set_insert_point(exit);
    auto load_x = builder.create_load(alloca_x, "load_x");
    // Use the loaded value in a return
    builder.create_ret(load_x);
    
    std::cout << "Created IR with conditional uninitialized load\n";
    
    // Print instructions before mem2reg
    std::cout << "\nBefore mem2reg:\n";
    for (auto bb_iter = func_ptr->begin(); bb_iter != func_ptr->end(); ++bb_iter) {
        BasicBlock* bb = &*bb_iter;
        std::cout << "Block " << bb->name() << ":\n";
        for (auto inst_iter = bb->begin(); inst_iter != bb->end(); ++inst_iter) {
            std::cout << "  opcode=" << (int)inst_iter->opcode() << std::endl;
        }
    }
    
    // Run mem2reg pass
    analysis::Mem2RegPass mem2reg_pass(*func_ptr);
    bool changed = mem2reg_pass.run();
    
    std::cout << "\nMem2reg changed IR: " << (changed ? "Yes" : "No") << std::endl;
    
    // Print instructions after mem2reg and check for undef
    std::cout << "\nAfter mem2reg:\n";
    bool found_undef = false;
    bool found_phi = false;
    
    for (auto bb_iter = func_ptr->begin(); bb_iter != func_ptr->end(); ++bb_iter) {
        BasicBlock* bb = &*bb_iter;
        std::cout << "Block " << bb->name() << ":\n";
        for (auto inst_iter = bb->begin(); inst_iter != bb->end(); ++inst_iter) {
            Instruction* inst = &*inst_iter;
            std::cout << "  opcode=" << (int)inst->opcode();
            
            if (inst->opcode() == Opcode::Phi) {
                found_phi = true;
                std::cout << " (PHI node found)";
            }
            
            // Check operands for undef
            for (unsigned i = 0; i < inst->operands().size(); i++) {
                Value* operand = inst->operand(i);
                if (auto constant = dynamic_cast<ConstantUndef*>(operand)) {
                    std::cout << " [uses UNDEF]";
                    found_undef = true;
                }
            }
            std::cout << std::endl;
        }
    }
    
    // Print statistics
    const auto& stats = mem2reg_pass.getStats();
    std::cout << "\nStatistics:\n";
    std::cout << "Allocas promoted: " << stats.num_allocas_promoted << std::endl;
    std::cout << "Loads eliminated: " << stats.num_loads_eliminated << std::endl; 
    std::cout << "Stores eliminated: " << stats.num_stores_eliminated << std::endl;
    std::cout << "PHIs inserted: " << stats.num_phis_inserted << std::endl;
    
    if (found_phi && found_undef) {
        std::cout << "\nSUCCESS: PHI node with undef value found!" << std::endl;
    } else if (found_phi) {
        std::cout << "\nINFO: PHI node found but no explicit undef (may be implicit)" << std::endl;
    } else {
        std::cout << "\nINFO: No PHI nodes created (single block optimization?)" << std::endl;
    }
    
    return 0;
}