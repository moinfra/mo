#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <memory>

#include "parser.h"
#include "type_checker.h"
#include "ir_generator.h"
#include "ir_printer.h"
#include "machine.h"
#include "diagnostics.h"
#include "target_machine.h"
#include "reg_alloc/lsra.h"
#include "codegen/frame_lowering.h"
#include "analysis/constant_folding.h"
#include "pass.h"
#include "analysis/analysis.h"
#include "analysis/dominator_tree_analysis.h"
#include "analysis/dominance_frontier_analysis.h"
#include "analysis/constant_folding_pass.h"
#include "analysis/mem2reg_pass.h"

using namespace ast;


int main(int argc, char *argv[])
{
    if (argc < 2)
    {
        std::cerr << "Usage: " << argv[0] << " <source_file.mo> [--emit-ir] [--target=<arch>]" << std::endl;
        std::cerr << "  Supported targets: riscv64, arm64" << std::endl;
        return 1;
    }

    std::string filename = argv[1];
    bool emit_ir = false;
    TargetMachineRegistry::TargetType target_type = TargetMachineRegistry::TargetType::RISCV64;  // Default to RISC-V

    // Parse command line options
    for (int i = 2; i < argc; i++)
    {
        std::string arg = argv[i];
        if (arg == "--emit-ir") {
            emit_ir = true;
        } else if (arg.substr(0, 9) == "--target=") {
            std::string target = arg.substr(9);
            try {
                target_type = TargetMachineRegistry::parseTargetString(target);
            } catch (const std::exception& e) {
                std::cerr << "Error: " << e.what() << std::endl;
                auto supported = TargetMachineRegistry::getSupportedTargets();
                std::cerr << "Supported targets: ";
                for (size_t i = 0; i < supported.size(); ++i) {
                    if (i > 0) std::cerr << ", ";
                    std::cerr << supported[i];
                }
                std::cerr << std::endl;
                return 1;
            }
        } else {
            std::cerr << "Warning: Unknown option: " << arg << std::endl;
        }
    }

    // Read source file
    std::ifstream file(filename);
    if (!file.is_open())
    {
        std::cerr << "Error: Could not open file " << filename << std::endl;
        return 1;
    }

    std::stringstream buffer;
    buffer << file.rdbuf();
    std::string source_code = buffer.str();

    try
    {
        // Step 1: Parse
        std::cout << "=== Parsing ===" << std::endl;
        Parser parser(source_code);
        auto program = std::make_unique<Program>(parser.parse());
        
        if (parser.errors().size() > 0) {
            std::cerr << "Parse errors:" << std::endl;
            for (const auto &error : parser.errors()) {
                std::cerr << error << std::endl;
            }
            return 1;
        }
        std::cout << "Parse successful" << std::endl;

        // Step 2: Type checking with diagnostics
        std::cout << "\n=== Type Checking ===" << std::endl;
        diagnostics::DiagnosticsEngine diagnostics;
        diagnostics.set_current_file(filename);
        
        TypeChecker type_checker(program.get(), &diagnostics);
        auto type_result = type_checker.check();
        
        // Print all diagnostics
        if (diagnostics.has_errors() || diagnostics.has_warnings()) {
            diagnostics.print_all();
        }
        
        if (diagnostics.has_errors()) {
            std::cerr << "\nType checking failed with " << diagnostics.error_count() << " error(s)." << std::endl;
            return 1;
        }
        
        std::cout << "Type check completed successfully" << std::endl;

        // Step 3: IR Generation
        std::cout << "\n=== IR Generation ===" << std::endl;
        
        // Create a module first
        auto module = std::make_unique<Module>("test_module");
        IRGenerator ir_gen(module.get());
        ir_gen.generate(*program);
        
        std::cout << "IR generation successful" << std::endl;

        // Step 3.5: IR Optimization with Modern Pass System
        std::cout << "\n=== IR Optimization ===" << std::endl;
        
        // Setup analysis managers
        ModuleAnalysisManager MAM;
        FunctionAnalysisManager FAM(MAM);
        
        // Register required analyses
        FAM.registerAnalysis<DominatorTreeAnalysis, DominatorTreeResult>(
            std::make_unique<DominatorTreeAnalysis>());
        FAM.registerAnalysis<DominanceFrontierAnalysis, DominanceFrontierResult>(
            std::make_unique<DominanceFrontierAnalysis>());
        
        // Setup function pass manager with optimization pipeline
        FunctionPassManager FPM(FAM);
        FPM.addPass<analysis::ModernConstantFoldingPass>();
        FPM.addPass<analysis::ModernMem2RegPass>();
        
        std::cout << "Configured optimization pipeline: ConstantFolding + Mem2Reg" << std::endl;
        
        size_t total_functions_optimized = 0;
        for (const auto& function : module->functions()) {
            std::cout << "Optimizing function: " << function->name() << std::endl;
            
            // Run the pass pipeline on the function
            bool changed = FPM.run(*function);
            
            if (changed) {
                std::cout << "  Function optimized successfully" << std::endl;
                total_functions_optimized++;
            } else {
                std::cout << "  No optimizations applied" << std::endl;
            }
        }
        
        if (total_functions_optimized > 0) {
            std::cout << "IR optimization completed: " << total_functions_optimized 
                     << " function(s) optimized using modern Pass system" << std::endl;
        } else {
            std::cout << "IR optimization completed: no functions required optimization" << std::endl;
        }

        // Optionally emit IR
        if (emit_ir) {
            std::cout << "\n=== IR Output ===" << std::endl;
            IRPrinter::print_module(*module, std::cout);
        }

        // Step 4: Target-Specific Code Generation using TargetMachine
        auto target_machine = TargetMachineRegistry::createTargetMachine(target_type);
        const std::string& target_name = target_machine->getTargetName();
        std::cout << "\n=== " << target_name << " Code Generation ===" << std::endl;
        
        try {
            // Create machine module
            auto machine_module = std::make_unique<MachineModule>(module.get());
            target_machine->configureMachineModule(*machine_module);
            
            std::cout << "Converting IR to machine representation..." << std::endl;
            
            // Process each function in the module
            for (const auto& ir_function : module->functions()) {
                std::cout << "Processing function: " << ir_function->name() << std::endl;
                
                // Create machine function
                auto* machine_func = target_machine->createMachineFunction(ir_function, machine_module.get());
                
                // Instruction selection
                bool selection_success = target_machine->selectInstructions(*ir_function, *machine_func);
                
                if (!selection_success) {
                    std::cerr << target_name << " instruction selection failed for function: " 
                              << ir_function->name() << std::endl;
                    return 1;
                }
                
                std::cout << "Instruction selection successful for: " << ir_function->name() << std::endl;
                
                // Register allocation
                std::cout << "Running register allocation for: " << ir_function->name() << std::endl;
                
                // Compute live ranges
                std::cout << "Computing live ranges..." << std::endl;
                machine_func->live_range_analyzer()->compute();
                
                // Create and run LSRA
                auto allocator = std::make_unique<LinearScanRegisterAllocator>(*machine_func);
                std::cout << "Running LSRA algorithm..." << std::endl;
                RegAllocResult alloc_result = allocator->allocate_registers();
                
                if (!alloc_result.successful) {
                    std::cerr << target_name << " LSRA failed: " << alloc_result.error_message << std::endl;
                    return 1;
                }
                
                std::cout << "LSRA successful: " << alloc_result.num_spills << " spills, " 
                         << alloc_result.num_copies << " copies" << std::endl;
                
                // Apply register allocation
                machine_func->set_register_allocation_result(alloc_result);
                allocator->apply();
                std::cout << "Applied register allocation to machine instructions" << std::endl;
                machine_func->set_register_allocator(std::move(allocator));
                
                // Run frame lowering (spill code insertion and stack frame setup)
                std::cout << "Running frame lowering..." << std::endl;
                codegen::FrameLowering frame_lowering(target_machine->getRegisterInfo(), 
                                                      target_machine->getInstInfo());
                frame_lowering.processFunction(*machine_func);
                std::cout << "Frame lowering completed" << std::endl;
            }
            
            // Generate assembly
            std::string assembly = target_machine->emitAssembly(*machine_module);
            
            std::cout << "\n--- Generated " << target_name << " Assembly ---" << std::endl;
            std::cout << assembly << std::endl;
            
            // Write assembly to file
            std::string output_filename = filename.substr(0, filename.find_last_of('.')) + ".s";
            std::ofstream asm_file(output_filename);
            if (asm_file.is_open()) {
                asm_file << assembly;
                asm_file.close();
                std::cout << target_name << " assembly written to: " << output_filename << std::endl;
            } else {
                std::cerr << "Warning: Could not write " << target_name << " assembly to file " << output_filename << std::endl;
            }
            
            std::cout << "\n" << target_name << " code generation successful!" << std::endl;
        }
        catch (const std::exception& e) {
            std::cerr << target_name << " code generation failed: " << e.what() << std::endl;
            return 1;
        }

        std::cout << "\nCompilation successful!" << std::endl;
        return 0;
    }
    catch (const std::exception &e)
    {
        std::cerr << "Compilation failed: " << e.what() << std::endl;
        return 1;
    }
}