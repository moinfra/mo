#include "ir.h"
#include "analysis/dominator_tree.h"
#include "mo_debug.h"
#include <iostream>

using namespace analysis;

/**
 * Create a simple test function with if-else structure:
 * 
 *     entry
 *       |
 *      cond
 *     /    \
 *  then    else
 *     \    /
 *      exit
 */
std::unique_ptr<Function> createTestFunction() {
    auto module = std::make_unique<Module>("test_module");
    
    // Create function signature: int test()
    ParamList param_list;
    std::vector<Type*> param_types;
    Type* int_type = module->get_integer_type(32);
    auto func_type = module->get_function_type(int_type, param_types);
    auto function = std::make_unique<Function>("test", module.get(), int_type, param_list);
    
    // Create basic blocks
    auto entry = function->create_basic_block("entry");
    auto cond = function->create_basic_block("cond"); 
    auto then_bb = function->create_basic_block("then");
    auto else_bb = function->create_basic_block("else");
    auto exit_bb = function->create_basic_block("exit");
    
    // Build CFG edges (simplified - just set up predecessor/successor relationships)
    entry->add_successor(cond);
    cond->add_successor(then_bb);
    cond->add_successor(else_bb);
    then_bb->add_successor(exit_bb);
    else_bb->add_successor(exit_bb);
    
    return function;
}

/**
 * Create a nested loop test function:
 *
 *     entry
 *       |
 *   outer_loop
 *    /   |    \
 *  body  |     exit
 *   |    |      
 * inner_loop    
 *  /  \   |     
 * inner_body   
 *     \  /     
 *   outer_back 
 */
std::unique_ptr<Function> createNestedLoopFunction() {
    auto module = std::make_unique<Module>("test_module");
    
    ParamList param_list;
    std::vector<Type*> param_types;
    Type* int_type = module->get_integer_type(32);
    auto func_type = module->get_function_type(int_type, param_types);
    auto function = std::make_unique<Function>("nested_loop", module.get(), int_type, param_list);
    
    // Create basic blocks
    auto entry = function->create_basic_block("entry");
    auto outer_loop = function->create_basic_block("outer_loop");
    auto body = function->create_basic_block("body");
    auto inner_loop = function->create_basic_block("inner_loop");
    auto inner_body = function->create_basic_block("inner_body");
    auto outer_back = function->create_basic_block("outer_back");
    auto exit_bb = function->create_basic_block("exit");
    
    // Build CFG
    entry->add_successor(outer_loop);
    outer_loop->add_successor(body);
    outer_loop->add_successor(exit_bb);
    body->add_successor(inner_loop);
    inner_loop->add_successor(inner_body);
    inner_loop->add_successor(outer_back);
    inner_body->add_successor(inner_loop);
    outer_back->add_successor(outer_loop);
    
    return function;
}

void testSimpleIfElse() {
    std::cout << "\n=== Testing Simple If-Else Structure ===" << std::endl;
    
    auto function = createTestFunction();
    DominatorTree dom_tree(*function);
    
    std::cout << dom_tree.toString() << std::endl;
    
    // Verify some expected domination relationships
    auto entry = function->entry_block();
    BasicBlock* cond = nullptr;
    BasicBlock* then_bb = nullptr; 
    BasicBlock* else_bb = nullptr;
    BasicBlock* exit_bb = nullptr;
    
    // Find blocks by name
    for (auto& bb : *function) {
        if (bb->name() == "cond") cond = bb.get();
        else if (bb->name() == "then") then_bb = bb.get();
        else if (bb->name() == "else") else_bb = bb.get();
        else if (bb->name() == "exit") exit_bb = bb.get();
    }
    
    // Test expected dominance relationships
    assert(dom_tree.dominates(entry, cond));
    assert(dom_tree.dominates(entry, then_bb));
    assert(dom_tree.dominates(entry, else_bb)); 
    assert(dom_tree.dominates(entry, exit_bb));
    assert(dom_tree.dominates(cond, then_bb));
    assert(dom_tree.dominates(cond, else_bb));
    assert(!dom_tree.dominates(then_bb, else_bb)); // then doesn't dominate else
    assert(!dom_tree.dominates(else_bb, then_bb)); // else doesn't dominate then
    
    // Verify verification passes
    assert(dom_tree.verify());
    
    std::cout << "✓ Simple if-else dominator tree test passed!" << std::endl;
}

void testNestedLoop() {
    std::cout << "\n=== Testing Nested Loop Structure ===" << std::endl;
    
    auto function = createNestedLoopFunction();
    DominatorTree dom_tree(*function);
    
    std::cout << dom_tree.toString() << std::endl;
    
    // Verify verification passes
    assert(dom_tree.verify());
    
    std::cout << "✓ Nested loop dominator tree test passed!" << std::endl;
}

int main() {
    std::cout << "Running Dominator Tree Analysis Tests..." << std::endl;
    
    try {
        testSimpleIfElse();
        testNestedLoop();
        
        std::cout << "\n🎉 All dominator tree tests passed!" << std::endl;
        return 0;
    } catch (const std::exception& e) {
        std::cerr << "Test failed with exception: " << e.what() << std::endl;
        return 1;
    }
}