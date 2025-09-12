#pragma once

#include "target_machine.h"
#include "targets/arm64_target.h"
#include "targets/arm64_instruction_selector.h"
#include "targets/arm64_assembly_emitter.h"
#include <memory>

/**
 * ARM64TargetMachine - ARM64 specific target machine implementation
 */
class ARM64TargetMachine : public TargetMachine {
public:
    explicit ARM64TargetMachine(ARM64::ABIVersion abi = ARM64::ABIVersion::DARWIN);
    ~ARM64TargetMachine() override = default;

    // Target identification
    std::string getTargetName() const override { return "ARM64"; }
    std::string getTargetTriple() const override { return "aarch64-apple-darwin"; }

    // Component access
    const TargetRegisterInfo* getRegisterInfo() const override;
    const TargetInstInfo* getInstInfo() const override;
    codegen::InstructionSelector* getInstructionSelector() override;
    codegen::AssemblyEmitter* getAssemblyEmitter() override;

    // High-level compilation phases
    bool selectInstructions(const Function& ir_function, MachineFunction& machine_function) override;
    std::string emitAssembly(const MachineModule& machine_module) override;

    // Machine function creation helper
    MachineFunction* createMachineFunction(Function* ir_function, MachineModule* machine_module) override;

    // Target-specific configuration
    void configureMachineModule(MachineModule& machine_module) override;

    // ARM64 specific access
    ARM64::ABIVersion getABIVersion() const { return abi_version_; }

private:
    ARM64::ABIVersion abi_version_;
    std::unique_ptr<ARM64::ARM64Target> target_;
    std::unique_ptr<ARM64::ARM64InstructionSelector> instruction_selector_;
    std::unique_ptr<ARM64::ARM64AssemblyEmitter> assembly_emitter_;
};