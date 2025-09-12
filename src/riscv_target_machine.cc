#include "riscv_target_machine.h"
#include "machine.h"
#include "ir.h"
#include "mo_debug.h"

RISCVTargetMachine::RISCVTargetMachine(RISCV::ABIVersion abi) 
    : abi_version_(abi) {
    
    // Create RISC-V target components
    auto reg_info = std::make_unique<RISCV::RISCVRegisterInfo>(abi_version_);
    auto inst_info = std::make_unique<RISCV::RISCVTargetInstInfo>(abi_version_);
    
    // Store pointers before moving
    const auto* reg_info_ptr = reg_info.get();
    const auto* inst_info_ptr = inst_info.get();
    
    // Create target with ownership of components
    target_ = std::make_unique<RISCV::RISCVTarget>(std::move(reg_info), std::move(inst_info), abi_version_);
    
    // Create instruction selector and assembly emitter
    instruction_selector_ = std::make_unique<RISCV::RISCVInstructionSelector>(reg_info_ptr, inst_info_ptr);
    assembly_emitter_ = std::make_unique<RISCV::RISCVAssemblyEmitter>(reg_info_ptr, inst_info_ptr);
    
    MO_DEBUG("Created RISC-V target machine with ABI version: %d", static_cast<int>(abi_version_));
}

const TargetRegisterInfo* RISCVTargetMachine::getRegisterInfo() const {
    return target_->getRegisterInfo();
}

const TargetInstInfo* RISCVTargetMachine::getInstInfo() const {
    return target_->getInstInfo();
}

codegen::InstructionSelector* RISCVTargetMachine::getInstructionSelector() {
    return instruction_selector_.get();
}

codegen::AssemblyEmitter* RISCVTargetMachine::getAssemblyEmitter() {
    return assembly_emitter_.get();
}

bool RISCVTargetMachine::selectInstructions(const Function& ir_function, MachineFunction& machine_function) {
    MO_DEBUG("Running RISC-V instruction selection for function: %s", ir_function.name().c_str());
    
    return instruction_selector_->selectInstructions(ir_function, machine_function);
}

std::string RISCVTargetMachine::emitAssembly(const MachineModule& machine_module) {
    MO_DEBUG("Emitting RISC-V assembly");
    
    return assembly_emitter_->emit(machine_module);
}

MachineFunction* RISCVTargetMachine::createMachineFunction(Function* ir_function, MachineModule* machine_module) {
    return machine_module->create_machine_function(ir_function);
}

void RISCVTargetMachine::configureMachineModule(MachineModule& machine_module) {
    machine_module.set_target_info(getRegisterInfo(), getInstInfo());
    MO_DEBUG("Configured machine module for RISC-V target");
}