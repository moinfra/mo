#include "ir.h"
#include "ir_builder.h"
#include "ir_printer.h"
#include "analysis/mem2reg.h"
#include "mo_debug.h"
#include <iostream>
#include <sstream>

using namespace analysis;

/**
 * Create a simple if-else function with local variables:
 * 
 * fn test_if_else(x: int) -> int {
 *   let a: int;
 *   if (x > 0) {
 *     a = x + 1;
 *   } else {
 *     a = x - 1;
 *   }
 *   return a;
 * }
 */
std::unique_ptr<Function> createIfElseFunction() {
    auto module = std::make_unique<Module>("test_module");
    Type* int_type = module->get_integer_type(32);
    
    // Create function: int test_if_else(int x)
    ParamList params;
    params.push_back({"x", int_type});
    std::vector<Type*> param_types = {int_type};
    auto func_type = module->get_function_type(int_type, param_types);
    auto function = std::make_unique<Function>("test_if_else", module.get(), int_type, params);
    
    IRBuilder builder(module.get());
    
    // Create basic blocks
    auto entry = function->create_basic_block("entry");
    auto if_then = function->create_basic_block("if_then");
    auto if_else = function->create_basic_block("if_else");
    auto if_end = function->create_basic_block("if_end");
    
    // Build CFG
    entry->add_successor(if_then);
    entry->add_successor(if_else);
    if_then->add_successor(if_end);
    if_else->add_successor(if_end);
    
    // Build entry block
    builder.set_insert_point(entry);
    Value* x_param = function->arg(0);
    
    // Allocate local variable: let a: int;
    AllocaInst* a_alloca = builder.create_alloca(int_type, "a");
    
    // Condition: x > 0
    Value* zero = builder.get_int32(0);
    Value* cond = builder.create_icmp(ICmpInst::SGT, x_param, zero, "cond");
    builder.create_cond_br(cond, if_then, if_else);
    
    // Build then block: a = x + 1
    builder.set_insert_point(if_then);
    Value* one = builder.get_int32(1);
    Value* x_plus_1 = builder.create_add(x_param, one, "x_plus_1");
    builder.create_store(x_plus_1, a_alloca);
    builder.create_br(if_end);
    
    // Build else block: a = x - 1
    builder.set_insert_point(if_else);
    Value* x_minus_1 = builder.create_sub(x_param, one, "x_minus_1");
    builder.create_store(x_minus_1, a_alloca);
    builder.create_br(if_end);
    
    // Build end block: return a
    builder.set_insert_point(if_end);
    Value* a_load = builder.create_load(a_alloca, "a_load");
    builder.create_ret(a_load);
    
    return function;
}

/**
 * Create a loop function with local variables:
 * 
 * fn test_loop(n: int) -> int {
 *   let sum: int = 0;
 *   let i: int = 0;
 *   while (i < n) {
 *     sum = sum + i;
 *     i = i + 1;
 *   }
 *   return sum;
 * }
 */
std::unique_ptr<Function> createLoopFunction() {
    auto module = std::make_unique<Module>("test_module");
    Type* int_type = module->get_integer_type(32);
    
    // Create function: int test_loop(int n)
    ParamList params;
    params.push_back({"n", int_type});
    std::vector<Type*> param_types = {int_type};
    auto func_type = module->get_function_type(int_type, param_types);
    auto function = std::make_unique<Function>("test_loop", module.get(), int_type, params);
    
    IRBuilder builder(module.get());
    
    // Create basic blocks
    auto entry = function->create_basic_block("entry");
    auto loop_header = function->create_basic_block("loop_header");
    auto loop_body = function->create_basic_block("loop_body");
    auto loop_exit = function->create_basic_block("loop_exit");
    
    // Build CFG
    entry->add_successor(loop_header);
    loop_header->add_successor(loop_body);
    loop_header->add_successor(loop_exit);
    loop_body->add_successor(loop_header);
    
    // Build entry block
    builder.set_insert_point(entry);
    Value* n_param = function->arg(0);
    
    // Allocate local variables
    AllocaInst* sum_alloca = builder.create_alloca(int_type, "sum");
    AllocaInst* i_alloca = builder.create_alloca(int_type, "i");
    
    // Initialize: sum = 0, i = 0
    Value* zero = builder.get_int32(0);
    builder.create_store(zero, sum_alloca);
    builder.create_store(zero, i_alloca);
    builder.create_br(loop_header);
    
    // Build loop header: while (i < n)
    builder.set_insert_point(loop_header);
    Value* i_load = builder.create_load(i_alloca, "i_load");
    Value* cond = builder.create_icmp(ICmpInst::SLT, i_load, n_param, "cond");
    builder.create_cond_br(cond, loop_body, loop_exit);
    
    // Build loop body: sum = sum + i; i = i + 1;
    builder.set_insert_point(loop_body);
    Value* sum_load = builder.create_load(sum_alloca, "sum_load");
    Value* i_load2 = builder.create_load(i_alloca, "i_load2");
    Value* new_sum = builder.create_add(sum_load, i_load2, "new_sum");
    builder.create_store(new_sum, sum_alloca);
    
    Value* one = builder.get_int32(1);
    Value* new_i = builder.create_add(i_load2, one, "new_i");
    builder.create_store(new_i, i_alloca);
    builder.create_br(loop_header);
    
    // Build exit block: return sum
    builder.set_insert_point(loop_exit);
    Value* sum_final = builder.create_load(sum_alloca, "sum_final");
    builder.create_ret(sum_final);
    
    return function;
}

void testIfElseMem2Reg() {
    std::cout << "\n=== Testing Mem2Reg on If-Else Function ===\n";
    
    auto function = createIfElseFunction();
    
    std::cout << "=== Original IR ===\n";
    std::ostringstream before;
    IRPrinter::print_function(*function, before);
    std::cout << before.str() << "\n";
    
    // Run Mem2Reg pass
    Mem2RegPass mem2reg_pass(*function);
    bool changed = mem2reg_pass.run();
    
    std::cout << "=== After Mem2Reg ===\n";
    std::ostringstream after;
    IRPrinter::print_function(*function, after);
    std::cout << after.str() << "\n";
    
    const auto& stats = mem2reg_pass.getStats();
    std::cout << "=== Stats ===\n";
    std::cout << "Allocas promoted: " << stats.num_allocas_promoted << "\n";
    std::cout << "Loads eliminated: " << stats.num_loads_eliminated << "\n"; 
    std::cout << "Stores eliminated: " << stats.num_stores_eliminated << "\n";
    std::cout << "PHIs inserted: " << stats.num_phis_inserted << "\n";
    
    assert(changed);
    assert(stats.num_allocas_promoted == 1);
    assert(stats.num_loads_eliminated == 1);
    assert(stats.num_stores_eliminated == 2);
    assert(stats.num_phis_inserted == 1);
    
    // Verify no allocas, loads, or stores remain for promoted variables
    for (auto& bb : *function) {
        for (auto& inst : *bb) {
            if (auto* alloca = dynamic_cast<AllocaInst*>(&inst)) {
                // Should not have any allocas for variables named 'a'
                assert(alloca->name() != "a");
            }
        }
    }
    
    std::cout << "✓ If-else Mem2Reg test passed!\n";
}

void testLoopMem2Reg() {
    std::cout << "\n=== Testing Mem2Reg on Loop Function ===\n";
    
    auto function = createLoopFunction();
    
    std::cout << "=== Original IR ===\n";
    std::ostringstream before;
    IRPrinter::print_function(*function, before);
    std::cout << before.str() << "\n";
    
    // Run Mem2Reg pass
    Mem2RegPass mem2reg_pass(*function);
    bool changed = mem2reg_pass.run();
    
    std::cout << "=== After Mem2Reg ===\n";
    std::ostringstream after;
    IRPrinter::print_function(*function, after);
    std::cout << after.str() << "\n";
    
    const auto& stats = mem2reg_pass.getStats();
    std::cout << "=== Stats ===\n";
    std::cout << "Allocas promoted: " << stats.num_allocas_promoted << "\n";
    std::cout << "Loads eliminated: " << stats.num_loads_eliminated << "\n";
    std::cout << "Stores eliminated: " << stats.num_stores_eliminated << "\n";
    std::cout << "PHIs inserted: " << stats.num_phis_inserted << "\n";
    
    assert(changed);
    assert(stats.num_allocas_promoted == 2); // sum and i
    assert(stats.num_phis_inserted >= 2); // At least one PHI for sum and i in loop header
    
    std::cout << "✓ Loop Mem2Reg test passed!\n";
}

int main() {
    std::cout << "Running Mem2Reg Pass Tests...\n";
    
    try {
        testIfElseMem2Reg();
        testLoopMem2Reg();
        
        std::cout << "\n🎉 All Mem2Reg tests passed!\n";
        return 0;
    } catch (const std::exception& e) {
        std::cerr << "Test failed with exception: " << e.what() << std::endl;
        return 1;
    }
}