// compiler_end_to_end_test.cc - Full compiler pipeline tests

#include <gtest/gtest.h>
#include <memory>
#include <string>
#include <fstream>
#include <sstream>

#include "../src/parser.h"
#include "../src/type_checker.h"
#include "../src/ir_generator.h"
#include "../src/diagnostics.h"
#include "../src/target_machine.h"
#include "../src/reg_alloc/lsra.h"

using namespace ast;

class CompilerEndToEndTest : public ::testing::Test {
protected:
    struct CompilationResult {
        bool success;
        std::string error_message;
        std::string assembly;
        
        CompilationResult(bool s, const std::string& err = "", const std::string& asm_code = "") 
            : success(s), error_message(err), assembly(asm_code) {}
    };
    
    CompilationResult compileSource(const std::string& source_code, 
                                  TargetMachineRegistry::TargetType target_type) {
        try {
            // Step 1: Parse
            Parser parser(source_code);
            auto program = std::make_unique<Program>(parser.parse());
            
            if (parser.errors().size() > 0) {
                std::stringstream err;
                err << "Parse errors: ";
                for (const auto& error : parser.errors()) {
                    err << error << "; ";
                }
                return CompilationResult(false, err.str());
            }
            
            // Step 2: Type checking
            diagnostics::DiagnosticsEngine diagnostics;
            diagnostics.set_current_file("test_source.mo");
            
            TypeChecker type_checker(program.get(), &diagnostics);
            auto type_result = type_checker.check();
            
            if (diagnostics.has_errors()) {
                std::stringstream err;
                err << "Type checking failed with " << diagnostics.error_count() << " error(s)";
                return CompilationResult(false, err.str());
            }
            
            // Step 3: IR Generation
            auto module = std::make_unique<Module>("test_module");
            IRGenerator ir_gen(module.get());
            ir_gen.generate(*program);
            
            // Step 4: Target-specific compilation using TargetMachine
            auto target_machine = TargetMachineRegistry::createTargetMachine(target_type);
            
            auto machine_module = std::make_unique<MachineModule>(module.get());
            target_machine->configureMachineModule(*machine_module);
            
            // Process each function
            for (const auto& ir_function : module->functions()) {
                auto* machine_func = target_machine->createMachineFunction(ir_function, machine_module.get());
                
                // Instruction selection
                if (!target_machine->selectInstructions(*ir_function, *machine_func)) {
                    return CompilationResult(false, "Instruction selection failed for function: " + ir_function->name());
                }
                
                // Register allocation
                machine_func->live_range_analyzer()->compute();
                
                auto allocator = std::make_unique<LinearScanRegisterAllocator>(*machine_func);
                RegAllocResult alloc_result = allocator->allocate_registers();
                
                if (!alloc_result.successful) {
                    return CompilationResult(false, "LSRA failed: " + alloc_result.error_message);
                }
                
                machine_func->set_register_allocation_result(alloc_result);
                allocator->apply();
                machine_func->set_register_allocator(std::move(allocator));
            }
            
            // Generate assembly
            std::string assembly = target_machine->emitAssembly(*machine_module);
            
            return CompilationResult(true, "", assembly);
            
        } catch (const std::exception& e) {
            return CompilationResult(false, std::string("Exception: ") + e.what());
        }
    }
    
    void testCompilationOnBothTargets(const std::string& source_code, 
                                     const std::string& test_name) {
        std::cout << "\n=== Testing " << test_name << " ===" << std::endl;
        
        // Test RISC-V target
        auto riscv_result = compileSource(source_code, TargetMachineRegistry::TargetType::RISCV64);
        EXPECT_TRUE(riscv_result.success) << "RISC-V compilation failed for " << test_name 
                                          << ": " << riscv_result.error_message;
        
        if (riscv_result.success) {
            EXPECT_FALSE(riscv_result.assembly.empty());
            std::cout << "RISC-V compilation successful ✓" << std::endl;
        }
        
        // Test ARM64 target
        auto arm64_result = compileSource(source_code, TargetMachineRegistry::TargetType::ARM64);
        EXPECT_TRUE(arm64_result.success) << "ARM64 compilation failed for " << test_name 
                                         << ": " << arm64_result.error_message;
        
        if (arm64_result.success) {
            EXPECT_FALSE(arm64_result.assembly.empty());
            std::cout << "ARM64 compilation successful ✓" << std::endl;
        }
        
        // Print assembly outputs for debugging
        if (riscv_result.success) {
            std::cout << "\n--- RISC-V Assembly ---" << std::endl;
            std::cout << riscv_result.assembly << std::endl;
        }
        if (arm64_result.success) {
            std::cout << "\n--- ARM64 Assembly ---" << std::endl;
            std::cout << arm64_result.assembly << std::endl;
        }
    }
};

TEST_F(CompilerEndToEndTest, SimpleFunction) {
    const std::string source = R"(
        fn add(a: i32, b: i32) -> i32 {
            return a + b;
        }
    )";
    
    testCompilationOnBothTargets(source, "SimpleFunction");
}

TEST_F(CompilerEndToEndTest, FunctionWithLocalVariables) {
    const std::string source = R"(
        fn complex_math(x: i32, y: i32) -> i32 {
            let a = x + y;
            let b = x * y;
            let c = a - b;
            return c + x;
        }
    )";
    
    testCompilationOnBothTargets(source, "FunctionWithLocalVariables");
}

TEST_F(CompilerEndToEndTest, MultipleFunctions) {
    const std::string source = R"(
        fn helper(x: i32) -> i32 {
            return x * 2;
        }
        
        fn main(a: i32, b: i32) -> i32 {
            let result = helper(a) + helper(b);
            return result;
        }
    )";
    
    testCompilationOnBothTargets(source, "MultipleFunctions");
}

TEST_F(CompilerEndToEndTest, ArithmeticOperations) {
    const std::string source = R"(
        fn arithmetic_test(a: i32, b: i32, c: i32) -> i32 {
            let add_result = a + b;
            let sub_result = c - a;
            let mul_result = b * c;
            let combined = add_result + sub_result + mul_result;
            return combined;
        }
    )";
    
    testCompilationOnBothTargets(source, "ArithmeticOperations");
}

// Test for LSRA stress case - many variables to exercise register allocation
TEST_F(CompilerEndToEndTest, RegisterAllocationStress) {
    const std::string source = R"(
        fn register_stress(p1: i32, p2: i32, p3: i32, p4: i32) -> i32 {
            let v1 = p1 + p2;
            let v2 = p2 + p3;
            let v3 = p3 + p4;
            let v4 = p4 + p1;
            let v5 = v1 + v2;
            let v6 = v2 + v3;
            let v7 = v3 + v4;
            let v8 = v4 + v1;
            let v9 = v5 + v6;
            let v10 = v6 + v7;
            let v11 = v7 + v8;
            let v12 = v8 + v5;
            let final_result = v9 + v10 + v11 + v12;
            return final_result;
        }
    )";
    
    testCompilationOnBothTargets(source, "RegisterAllocationStress");
}

TEST_F(CompilerEndToEndTest, EmptyFunction) {
    const std::string source = R"(
        fn empty_function() {
            return;
        }
    )";
    
    testCompilationOnBothTargets(source, "EmptyFunction");
}

// Test that would have triggered LSRA boundary condition bug
TEST_F(CompilerEndToEndTest, LSRABoundaryConditionRegression) {
    const std::string source = R"(
        fn boundary_test(a: i32, b: i32, c: i32) -> i32 {
            let x = a + b;
            let y = b + c;
            let z = x + c;
            return y + z;
        }
    )";
    
    testCompilationOnBothTargets(source, "LSRABoundaryConditionRegression");
}

TEST_F(CompilerEndToEndTest, CompilationErrors) {
    // Test that compilation properly handles and reports errors
    
    // Syntax error
    const std::string syntax_error = R"(
        fn broken_syntax(a: i32 {
            return a + 1;
        }
    )";
    
    auto result = compileSource(syntax_error, TargetMachineRegistry::TargetType::RISCV64);
    EXPECT_FALSE(result.success);
    EXPECT_NE(result.error_message.find("Parse errors"), std::string::npos);
    
    // Type error  
    const std::string type_error = R"(
        fn type_mismatch(a: i32) -> i32 {
            return "string";
        }
    )";
    
    result = compileSource(type_error, TargetMachineRegistry::TargetType::RISCV64);
    EXPECT_FALSE(result.success);
    EXPECT_NE(result.error_message.find("Type checking failed"), std::string::npos);
}