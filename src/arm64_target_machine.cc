#include "arm64_target_machine.h"
#include "machine.h"
#include "ir.h"
#include "mo_debug.h"

ARM64TargetMachine::ARM64TargetMachine(ARM64::ABIVersion abi) 
    : abi_version_(abi) {
    
    // Create ARM64 target components
    auto reg_info = std::make_unique<ARM64::ARM64RegisterInfo>(abi_version_);
    auto inst_info = std::make_unique<ARM64::ARM64TargetInstInfo>(abi_version_);
    
    // Store pointers before moving
    const auto* reg_info_ptr = reg_info.get();
    const auto* inst_info_ptr = inst_info.get();
    
    // Create target with ownership of components
    target_ = std::make_unique<ARM64::ARM64Target>(std::move(reg_info), std::move(inst_info), abi_version_);
    
    // Create instruction selector and assembly emitter
    instruction_selector_ = std::make_unique<ARM64::ARM64InstructionSelector>(reg_info_ptr, inst_info_ptr);
    assembly_emitter_ = std::make_unique<ARM64::ARM64AssemblyEmitter>(reg_info_ptr, inst_info_ptr);
    
    MO_DEBUG("Created ARM64 target machine with ABI version: %d", static_cast<int>(abi_version_));
}

const TargetRegisterInfo* ARM64TargetMachine::getRegisterInfo() const {
    return target_->getRegisterInfo();
}

const TargetInstInfo* ARM64TargetMachine::getInstInfo() const {
    return target_->getInstInfo();
}

codegen::InstructionSelector* ARM64TargetMachine::getInstructionSelector() {
    return instruction_selector_.get();
}

codegen::AssemblyEmitter* ARM64TargetMachine::getAssemblyEmitter() {
    return assembly_emitter_.get();
}

bool ARM64TargetMachine::selectInstructions(const Function& ir_function, MachineFunction& machine_function) {
    MO_DEBUG("Running ARM64 instruction selection for function: %s", ir_function.name().c_str());
    
    return instruction_selector_->selectInstructions(ir_function, machine_function);
}

std::string ARM64TargetMachine::emitAssembly(const MachineModule& machine_module) {
    MO_DEBUG("Emitting ARM64 assembly");
    
    return assembly_emitter_->emit(machine_module);
}

MachineFunction* ARM64TargetMachine::createMachineFunction(Function* ir_function, MachineModule* machine_module) {
    return machine_module->create_machine_function(ir_function);
}

void ARM64TargetMachine::configureMachineModule(MachineModule& machine_module) {
    machine_module.set_target_info(getRegisterInfo(), getInstInfo());
    MO_DEBUG("Configured machine module for ARM64 target");
}