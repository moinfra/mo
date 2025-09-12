#include "ir.h"
#include "analysis/dominator_tree.h"
#include "analysis/dominance_frontier.h"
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
    
    // Build CFG edges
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

void testSimpleIfElseDominanceFrontier() {
    std::cout << "\n=== Testing Simple If-Else Dominance Frontier ===\n";
    
    auto function = createTestFunction();
    DominatorTree dom_tree(*function);
    DominanceFrontier df(*function, dom_tree);
    
    std::cout << dom_tree.toString() << std::endl;
    std::cout << df.toString() << std::endl;
    
    // Find blocks by name
    BasicBlock* entry = function->entry_block();
    BasicBlock* cond = nullptr;
    BasicBlock* then_bb = nullptr; 
    BasicBlock* else_bb = nullptr;
    BasicBlock* exit_bb = nullptr;
    
    for (auto& bb : *function) {
        if (bb->name() == "cond") cond = bb.get();
        else if (bb->name() == "then") then_bb = bb.get();
        else if (bb->name() == "else") else_bb = bb.get();
        else if (bb->name() == "exit") exit_bb = bb.get();
    }
    
    // Manual calculation of expected dominance frontiers:
    // DF(entry) = {} (entry dominates all its successors)
    // DF(cond) = {} (cond dominates both then and else)  
    // DF(then) = {exit} (then dominates a predecessor of exit but doesn't dominate exit)
    // DF(else) = {exit} (else dominates a predecessor of exit but doesn't dominate exit)
    // DF(exit) = {} (exit has no successors)
    
    const auto& df_entry = df.getDominanceFrontier(entry);
    const auto& df_cond = df.getDominanceFrontier(cond);
    const auto& df_then = df.getDominanceFrontier(then_bb);
    const auto& df_else = df.getDominanceFrontier(else_bb);
    const auto& df_exit = df.getDominanceFrontier(exit_bb);
    
    // Verify expected dominance frontiers
    assert(df_entry.empty());
    assert(df_cond.empty());
    assert(df_then.size() == 1 && df_then.count(exit_bb) == 1);
    assert(df_else.size() == 1 && df_else.count(exit_bb) == 1);
    assert(df_exit.empty());
    
    // Verify verification passes
    assert(df.verify());
    
    std::cout << "✓ Simple if-else dominance frontier test passed!\n";
}

void testNestedLoopDominanceFrontier() {
    std::cout << "\n=== Testing Nested Loop Dominance Frontier ===\n";
    
    auto function = createNestedLoopFunction();
    DominatorTree dom_tree(*function);
    DominanceFrontier df(*function, dom_tree);
    
    std::cout << dom_tree.toString() << std::endl;
    std::cout << df.toString() << std::endl;
    
    // Find blocks by name
    BasicBlock* entry = function->entry_block();
    BasicBlock* outer_loop = nullptr;
    BasicBlock* body = nullptr;
    BasicBlock* inner_loop = nullptr;
    BasicBlock* inner_body = nullptr;
    BasicBlock* outer_back = nullptr;
    BasicBlock* exit_bb = nullptr;
    
    for (auto& bb : *function) {
        if (bb->name() == "outer_loop") outer_loop = bb.get();
        else if (bb->name() == "body") body = bb.get();
        else if (bb->name() == "inner_loop") inner_loop = bb.get();
        else if (bb->name() == "inner_body") inner_body = bb.get();
        else if (bb->name() == "outer_back") outer_back = bb.get();
        else if (bb->name() == "exit") exit_bb = bb.get();
    }
    
    // Manual calculation of expected dominance frontiers:
    // DF(entry) = {}
    // DF(outer_loop) = {outer_loop} (outer_back -> outer_loop creates back edge)
    // DF(body) = {outer_loop} (inherited from outer_back via up DF)
    // DF(inner_loop) = {inner_loop, outer_loop} (inner_body -> inner_loop back edge + inherited)
    // DF(inner_body) = {inner_loop} (inner_body -> inner_loop is a back edge)
    // DF(outer_back) = {outer_loop} (outer_back -> outer_loop is a back edge)
    // DF(exit) = {}
    
    const auto& df_entry = df.getDominanceFrontier(entry);
    const auto& df_outer_loop = df.getDominanceFrontier(outer_loop);
    const auto& df_body = df.getDominanceFrontier(body);
    const auto& df_inner_loop = df.getDominanceFrontier(inner_loop);
    const auto& df_inner_body = df.getDominanceFrontier(inner_body);
    const auto& df_outer_back = df.getDominanceFrontier(outer_back);
    const auto& df_exit = df.getDominanceFrontier(exit_bb);
    
    // Verify expected dominance frontiers
    assert(df_entry.empty());
    assert(df_outer_loop.size() == 1 && df_outer_loop.count(outer_loop) == 1);
    assert(df_body.size() == 1 && df_body.count(outer_loop) == 1);
    assert(df_inner_loop.size() == 2 && df_inner_loop.count(inner_loop) == 1 && df_inner_loop.count(outer_loop) == 1);
    assert(df_inner_body.size() == 1 && df_inner_body.count(inner_loop) == 1);
    assert(df_outer_back.size() == 1 && df_outer_back.count(outer_loop) == 1);
    assert(df_exit.empty());
    
    // Verify verification passes
    assert(df.verify());
    
    std::cout << "✓ Nested loop dominance frontier test passed!\n";
}

/**
 * Create a more complex test with multiple merge points:
 *
 *    entry
 *      |
 *    split1
 *    /    \
 * left1  right1
 *   |      |
 * split2  merge1
 *  /  \    /  \
 * left2 right2  |
 *   \    /      |
 *   merge2------+
 *      |
 *    final
 */
std::unique_ptr<Function> createComplexFunction() {
    auto module = std::make_unique<Module>("test_module");
    
    ParamList param_list;
    std::vector<Type*> param_types;
    Type* int_type = module->get_integer_type(32);
    auto func_type = module->get_function_type(int_type, param_types);
    auto function = std::make_unique<Function>("complex", module.get(), int_type, param_list);
    
    // Create basic blocks
    auto entry = function->create_basic_block("entry");
    auto split1 = function->create_basic_block("split1");
    auto left1 = function->create_basic_block("left1");
    auto right1 = function->create_basic_block("right1");
    auto split2 = function->create_basic_block("split2");
    auto left2 = function->create_basic_block("left2");
    auto right2 = function->create_basic_block("right2");
    auto merge1 = function->create_basic_block("merge1");
    auto merge2 = function->create_basic_block("merge2");
    auto final_bb = function->create_basic_block("final");
    
    // Build CFG
    entry->add_successor(split1);
    split1->add_successor(left1);
    split1->add_successor(right1);
    left1->add_successor(split2);
    right1->add_successor(merge1);
    split2->add_successor(left2);
    split2->add_successor(right2);
    left2->add_successor(merge2);
    right2->add_successor(merge2);
    merge1->add_successor(merge2);
    merge2->add_successor(final_bb);
    
    return function;
}

void testComplexDominanceFrontier() {
    std::cout << "\n=== Testing Complex Dominance Frontier ===\n";
    
    auto function = createComplexFunction();
    DominatorTree dom_tree(*function);
    DominanceFrontier df(*function, dom_tree);
    
    std::cout << dom_tree.toString() << std::endl;
    std::cout << df.toString() << std::endl;
    
    // Verify verification passes
    assert(df.verify());
    
    std::cout << "✓ Complex dominance frontier test passed!\n";
}

int main() {
    std::cout << "Running Dominance Frontier Analysis Tests...\n";
    
    try {
        testSimpleIfElseDominanceFrontier();
        testNestedLoopDominanceFrontier();
        testComplexDominanceFrontier();
        
        std::cout << "\n🎉 All dominance frontier tests passed!\n";
        return 0;
    } catch (const std::exception& e) {
        std::cerr << "Test failed with exception: " << e.what() << std::endl;
        return 1;
    }
}