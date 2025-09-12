#pragma once

#include "target_machine.h"
#include "targets/riscv_target.h"
#include "targets/riscv_instruction_selector.h"
#include "targets/riscv_assembly_emitter.h"
#include <memory>

/**
 * RISCVTargetMachine - RISC-V specific target machine implementation
 */
class RISCVTargetMachine : public TargetMachine {
public:
    explicit RISCVTargetMachine(RISCV::ABIVersion abi = RISCV::ABIVersion::LP64D);
    ~RISCVTargetMachine() override = default;

    // Target identification
    std::string getTargetName() const override { return "RISC-V"; }
    std::string getTargetTriple() const override { return "riscv64-unknown-linux-gnu"; }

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

    // RISC-V specific access
    RISCV::ABIVersion getABIVersion() const { return abi_version_; }

private:
    RISCV::ABIVersion abi_version_;
    std::unique_ptr<RISCV::RISCVTarget> target_;
    std::unique_ptr<RISCV::RISCVInstructionSelector> instruction_selector_;
    std::unique_ptr<RISCV::RISCVAssemblyEmitter> assembly_emitter_;
};