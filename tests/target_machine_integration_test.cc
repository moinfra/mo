// target_machine_integration_test.cc - Integration tests for TargetMachine architecture

#include <gtest/gtest.h>
#include <memory>
#include <string>

#include "../src/ir.h"
#include "../src/ir_builder.h"
#include "../src/machine.h"
#include "../src/target_machine.h"
#include "../src/riscv_target_machine.h"
#include "../src/arm64_target_machine.h"
#include "../src/reg_alloc/lsra.h"

class TargetMachineIntegrationTest : public ::testing::Test {
protected:
    std::unique_ptr<Module> createTestModule() {
        return std::make_unique<Module>("target_machine_test_module");
    }
    
    Function* createSimpleAddFunction(Module* module) {
        auto int_type = module->get_integer_type(32);
        auto func_type = module->get_function_type(int_type, {int_type, int_type});
        auto* func = module->create_function("test_add", func_type);
        
        auto* entry = func->create_basic_block("entry");
        
        IRBuilder builder(module);
        builder.set_insert_point(entry);
        
        auto* add_inst = builder.create_add(func->arg(0), func->arg(1));
        builder.create_ret(add_inst);
        
        return func;
    }
    
    Function* createComplexFunction(Module* module) {
        // Create a function that exercises register allocation:
        // int complex_func(int a, int b, int c, int d) {
        //     int x = a + b;
        //     int y = c + d;
        //     int z = x * y;
        //     int w = z + a;
        //     return w + x;
        // }
        
        auto int_type = module->get_integer_type(32);
        auto func_type = module->get_function_type(int_type, 
            {int_type, int_type, int_type, int_type});
        auto* func = module->create_function("complex_func", func_type);
        
        auto* entry = func->create_basic_block("entry");
        
        IRBuilder builder(module);
        builder.set_insert_point(entry);
        
        // x = a + b
        auto* x = builder.create_add(func->arg(0), func->arg(1));
        // y = c + d  
        auto* y = builder.create_add(func->arg(2), func->arg(3));
        // z = x * y
        auto* z = builder.create_mul(x, y);
        // w = z + a
        auto* w = builder.create_add(z, func->arg(0));
        // return w + x
        auto* result = builder.create_add(w, x);
        builder.create_ret(result);
        
        return func;
    }
    
    void runTargetMachineTest(TargetMachineRegistry::TargetType target_type, 
                             const std::string& expected_target_name) {
        auto module = createTestModule();
        auto* simple_func = createSimpleAddFunction(module.get());
        auto* complex_func = createComplexFunction(module.get());
        
        // Create target machine
        auto target_machine = TargetMachineRegistry::createTargetMachine(target_type);
        ASSERT_NE(target_machine, nullptr);
        EXPECT_EQ(target_machine->getTargetName(), expected_target_name);
        
        // Create machine module and configure
        auto machine_module = std::make_unique<MachineModule>(module.get());
        target_machine->configureMachineModule(*machine_module);
        
        // Test both functions
        for (auto* ir_function : {simple_func, complex_func}) {
            // Create machine function
            auto* machine_func = target_machine->createMachineFunction(ir_function, machine_module.get());
            ASSERT_NE(machine_func, nullptr);
            
            // Instruction selection
            bool selection_success = target_machine->selectInstructions(*ir_function, *machine_func);
            EXPECT_TRUE(selection_success) << "Instruction selection failed for " 
                                           << ir_function->name() << " on " << expected_target_name;
            
            // Register allocation (testing LSRA improvements)
            machine_func->live_range_analyzer()->compute();
            
            auto allocator = std::make_unique<LinearScanRegisterAllocator>(*machine_func);
            RegAllocResult alloc_result = allocator->allocate_registers();
            
            EXPECT_TRUE(alloc_result.successful) << "LSRA failed for " 
                                                << ir_function->name() << " on " << expected_target_name
                                                << ": " << alloc_result.error_message;
            
            // Apply allocation
            machine_func->set_register_allocation_result(alloc_result);
            allocator->apply();
            machine_func->set_register_allocator(std::move(allocator));
        }
        
        // Generate assembly
        std::string assembly = target_machine->emitAssembly(*machine_module);
        EXPECT_FALSE(assembly.empty()) << "Assembly generation failed for " << expected_target_name;
        
        // Basic assembly validation
        EXPECT_NE(assembly.find(".text"), std::string::npos) 
            << "Assembly missing .text section for " << expected_target_name;
        EXPECT_NE(assembly.find("test_add"), std::string::npos) 
            << "Assembly missing test_add function for " << expected_target_name;
        EXPECT_NE(assembly.find("complex_func"), std::string::npos) 
            << "Assembly missing complex_func function for " << expected_target_name;
        
        std::cout << "\n=== " << expected_target_name << " Assembly Output ===" << std::endl;
        std::cout << assembly << std::endl;
    }
};

TEST_F(TargetMachineIntegrationTest, RISCVTargetMachine) {
    runTargetMachineTest(TargetMachineRegistry::TargetType::RISCV64, "RISC-V");
}

TEST_F(TargetMachineIntegrationTest, ARM64TargetMachine) {
    runTargetMachineTest(TargetMachineRegistry::TargetType::ARM64, "ARM64");
}

TEST_F(TargetMachineIntegrationTest, TargetMachineFactory) {
    // Test factory methods
    auto supported_targets = TargetMachineRegistry::getSupportedTargets();
    EXPECT_EQ(supported_targets.size(), 2);
    EXPECT_TRUE(std::find(supported_targets.begin(), supported_targets.end(), "riscv64") != supported_targets.end());
    EXPECT_TRUE(std::find(supported_targets.begin(), supported_targets.end(), "arm64") != supported_targets.end());
    
    // Test parsing
    EXPECT_EQ(TargetMachineRegistry::parseTargetString("riscv64"), TargetMachineRegistry::TargetType::RISCV64);
    EXPECT_EQ(TargetMachineRegistry::parseTargetString("RISCV"), TargetMachineRegistry::TargetType::RISCV64);
    EXPECT_EQ(TargetMachineRegistry::parseTargetString("arm64"), TargetMachineRegistry::TargetType::ARM64);
    EXPECT_EQ(TargetMachineRegistry::parseTargetString("AARCH64"), TargetMachineRegistry::TargetType::ARM64);
    
    // Test error handling
    EXPECT_THROW(TargetMachineRegistry::parseTargetString("unknown"), std::runtime_error);
}

// Regression test for LSRA boundary condition fixes (Commit 3.1)
TEST_F(TargetMachineIntegrationTest, LSRABoundaryConditionRegression) {
    auto module = createTestModule();
    
    // Create a function that would trigger the boundary condition bug:
    // This creates intervals that end exactly at boundary positions
    auto int_type = module->get_integer_type(32);
    auto func_type = module->get_function_type(int_type, {int_type, int_type, int_type});
    auto* func = module->create_function("boundary_test", func_type);
    
    auto* entry = func->create_basic_block("entry");
    
    IRBuilder builder(module.get());
    builder.set_insert_point(entry);
    
    // Create a pattern that generates intervals ending at boundaries
    auto* t1 = builder.create_add(func->arg(0), func->arg(1));  // Live: [0, 2)
    auto* t2 = builder.create_add(func->arg(1), func->arg(2));  // Live: [0, 4) 
    auto* t3 = builder.create_add(t1, func->arg(2));            // Live: [2, 6)
    auto* result = builder.create_add(t2, t3);                  // Live: [4, 8)
    builder.create_ret(result);
    
    // Test with both targets to ensure LSRA fix works across architectures
    for (auto target_type : {TargetMachineRegistry::TargetType::RISCV64, 
                            TargetMachineRegistry::TargetType::ARM64}) {
        auto target_machine = TargetMachineRegistry::createTargetMachine(target_type);
        
        auto machine_module = std::make_unique<MachineModule>(module.get());
        target_machine->configureMachineModule(*machine_module);
        
        auto* machine_func = target_machine->createMachineFunction(func, machine_module.get());
        ASSERT_TRUE(target_machine->selectInstructions(*func, *machine_func));
        
        // This would have failed with infinite loop in the old buggy LSRA
        machine_func->live_range_analyzer()->compute();
        
        auto allocator = std::make_unique<LinearScanRegisterAllocator>(*machine_func);
        RegAllocResult alloc_result = allocator->allocate_registers();
        
        EXPECT_TRUE(alloc_result.successful) 
            << "LSRA boundary condition regression test failed on " 
            << target_machine->getTargetName() << ": " << alloc_result.error_message;
        
        std::cout << "LSRA boundary test passed on " << target_machine->getTargetName() 
                  << " - spills: " << alloc_result.num_spills 
                  << ", copies: " << alloc_result.num_copies << std::endl;
    }
}