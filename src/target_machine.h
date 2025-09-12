#pragma once

#include "machine.h"
#include <memory>
#include <string>

// Forward declarations
class MachineFunction;
class MachineModule;
class Function;
class TargetRegisterInfo;
class TargetInstInfo;

namespace codegen {
    class InstructionSelector;
    class AssemblyEmitter;
}

/**
 * TargetMachine - Abstract base class for target-specific compilation
 * 
 * This class encapsulates all target-specific components and provides
 * a unified interface for code generation across different architectures.
 * It owns and manages the lifetime of target-specific components like
 * register info, instruction info, instruction selector, and assembly emitter.
 */
class TargetMachine {
public:
    virtual ~TargetMachine() = default;

    // Target identification
    virtual std::string getTargetName() const = 0;
    virtual std::string getTargetTriple() const = 0;

    // Component access
    virtual const TargetRegisterInfo* getRegisterInfo() const = 0;
    virtual const TargetInstInfo* getInstInfo() const = 0;
    virtual codegen::InstructionSelector* getInstructionSelector() = 0;
    virtual codegen::AssemblyEmitter* getAssemblyEmitter() = 0;

    // High-level compilation phases
    virtual bool selectInstructions(const Function& ir_function, MachineFunction& machine_function) = 0;
    virtual std::string emitAssembly(const MachineModule& machine_module) = 0;

    // Machine function creation helper
    virtual MachineFunction* createMachineFunction(Function* ir_function, MachineModule* machine_module) = 0;

    // Target-specific configuration
    virtual void configureMachineModule(MachineModule& machine_module) = 0;

protected:
    TargetMachine() = default;
};

/**
 * TargetMachineRegistry - Factory for creating target machines
 */
class TargetMachineRegistry {
public:
    enum class TargetType {
        RISCV64,
        ARM64
    };

    static std::unique_ptr<TargetMachine> createTargetMachine(TargetType target_type);
    static TargetType parseTargetString(const std::string& target_str);
    static std::vector<std::string> getSupportedTargets();

private:
    TargetMachineRegistry() = default;
};