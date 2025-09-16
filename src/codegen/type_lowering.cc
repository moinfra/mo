// type_lowering.cc - Implementation of type lowering pass
#include "type_lowering.h"
#include "../mo_debug.h"

namespace codegen {

//===----------------------------------------------------------------------===//
// TypeLowering Implementation  
//===----------------------------------------------------------------------===//

TypeLowering::TypeLowering(Module& module) 
    : module_(module) {
}

bool TypeLowering::lowerFunction(const Function& ir_func, MachineFunction& machine_func) {
    MO_DEBUG("Starting type lowering for function %s", ir_func.name().c_str());
    
    // Set current context
    current_machine_func_ = &machine_func;
    ir_value_to_vreg_.clear();
    next_virtual_reg_ = 1000;
    
    // For now, we'll assume the MachineBasicBlocks already exist and correspond 1:1 with IR BasicBlocks
    // This is a simplification for the initial implementation
    auto ir_bb_iter = ir_func.basic_blocks().begin();
    auto machine_bb_iter = machine_func.basic_blocks().begin();
    
    while (ir_bb_iter != ir_func.basic_blocks().end() && 
           machine_bb_iter != machine_func.basic_blocks().end()) {
        
        if (!lowerBasicBlock(**ir_bb_iter, **machine_bb_iter)) {
            MO_DEBUG("Failed to lower basic block");
            return false;
        }
        
        ++ir_bb_iter;
        ++machine_bb_iter;
    }
    
    MO_DEBUG("Type lowering completed for function %s: %zu calls, %zu returns, %zu pseudos",
             ir_func.name().c_str(), stats_.num_calls_lowered, 
             stats_.num_returns_lowered, stats_.num_pseudos_created);
    
    return true;
}

bool TypeLowering::lowerBasicBlock(const BasicBlock& ir_bb, MachineBasicBlock& mbb) {
    // Process each instruction in the basic block
    for (auto it = ir_bb.begin(); it != ir_bb.end(); ++it) {
        const Instruction& ir_inst = *it;
        
        if (!lowerInstruction(ir_inst, mbb)) {
            MO_DEBUG("Failed to lower instruction with opcode %d", static_cast<int>(ir_inst.opcode()));
            return false;
        }
    }
    
    return true;
}

bool TypeLowering::lowerInstruction(const Instruction& ir_inst, MachineBasicBlock& mbb) {
    switch (ir_inst.opcode()) {
        case Opcode::Call: {
            const auto& call_inst = static_cast<const CallInst&>(ir_inst);
            return lowerCallInstruction(call_inst, mbb);
        }
        
        case Opcode::Ret: {
            const auto& ret_inst = static_cast<const ReturnInst&>(ir_inst);
            return lowerReturnInstruction(ret_inst, mbb);
        }
        
        // For other instructions, we'll create a simple pseudo-instruction
        // that can be handled by the instruction selector
        case Opcode::Add:
        case Opcode::Sub:
        case Opcode::Mul:
        case Opcode::UDiv:
        case Opcode::SDiv:
        case Opcode::URem:
        case Opcode::SRem: {
            // Create a pseudo binary operation instruction
            auto pseudo_inst = std::make_unique<MachineInst>(
                static_cast<unsigned>(PseudoOpcode::PSEUDO_BINARY_OP),
                std::vector<MOperand>{
                    MOperand::create_imm(static_cast<int>(ir_inst.opcode())),  // Encode original opcode
                    MOperand::create_reg(getVirtualRegForValue(&ir_inst), true)  // Result register
                }
            );
            
            // Add operand registers
            for (size_t i = 0; i < ir_inst.operands().size(); i++) {
                unsigned operand_reg = getVirtualRegForValue(ir_inst.operand(i));
                pseudo_inst->add_operand(MOperand::create_reg(operand_reg, false));
            }
            
            mbb.append(std::move(pseudo_inst));
            stats_.num_pseudos_created++;
            return true;
        }
        
        case Opcode::Load:
        case Opcode::Store: {
            // Create a pseudo memory operation instruction
            auto opcode = (ir_inst.opcode() == Opcode::Load) ? 
                         PseudoOpcode::PSEUDO_LOAD : PseudoOpcode::PSEUDO_STORE;
                         
            auto pseudo_inst = std::make_unique<MachineInst>(
                static_cast<unsigned>(opcode),
                std::vector<MOperand>{}
            );
            
            if (ir_inst.opcode() == Opcode::Load) {
                // Load: result = load ptr
                pseudo_inst->add_operand(MOperand::create_reg(getVirtualRegForValue(&ir_inst), true));
                pseudo_inst->add_operand(MOperand::create_reg(getVirtualRegForValue(ir_inst.operand(0)), false));
            } else {
                // Store: store value, ptr
                pseudo_inst->add_operand(MOperand::create_reg(getVirtualRegForValue(ir_inst.operand(0)), false));
                pseudo_inst->add_operand(MOperand::create_reg(getVirtualRegForValue(ir_inst.operand(1)), false));
            }
            
            mbb.append(std::move(pseudo_inst));
            stats_.num_pseudos_created++;
            return true;
        }
        
        default:
            // For unhandled instructions, create a generic pseudo-instruction
            // The instruction selector will need to handle these appropriately
            MO_DEBUG("Creating generic pseudo-instruction for opcode %d", static_cast<int>(ir_inst.opcode()));
            
            auto pseudo_inst = std::make_unique<MachineInst>(
                static_cast<unsigned>(ir_inst.opcode()),  // Use original opcode
                std::vector<MOperand>{}
            );
            
            // Add result register if instruction has a result
            if (ir_inst.type() && !ir_inst.type()->is_void()) {
                pseudo_inst->add_operand(MOperand::create_reg(getVirtualRegForValue(&ir_inst), true));
            }
            
            // Add operand registers
            for (size_t i = 0; i < ir_inst.operands().size(); i++) {
                unsigned operand_reg = getVirtualRegForValue(ir_inst.operand(i));
                pseudo_inst->add_operand(MOperand::create_reg(operand_reg, false));
            }
            
            mbb.append(std::move(pseudo_inst));
            stats_.num_pseudos_created++;
            return true;
    }
}

bool TypeLowering::lowerCallInstruction(const CallInst& call_inst, MachineBasicBlock& mbb) {
    MO_DEBUG("Lowering call instruction");
    
    // Extract function name  
    auto* callee = call_inst.operand(0);
    std::string callee_name;
    if (auto* func = dynamic_cast<const Function*>(callee)) {
        callee_name = func->name();
    } else {
        callee_name = "unknown_func";
    }
    
    // 1. PSEUDO_CALL_SETUP: Setup arguments
    // This pseudo-instruction encodes the calling convention setup
    auto setup_inst = std::make_unique<MachineInst>(
        static_cast<unsigned>(PseudoOpcode::PSEUDO_CALL_SETUP),
        std::vector<MOperand>{}
    );
    
    // Add argument registers as operands
    for (size_t i = 1; i < call_inst.operands().size(); i++) {
        unsigned arg_reg = getVirtualRegForValue(call_inst.operand(i));
        setup_inst->add_operand(MOperand::create_reg(arg_reg, false));
    }
    
    mbb.append(std::move(setup_inst));
    
    // 2. PSEUDO_CALL: The actual function call
    auto call_pseudo = std::make_unique<MachineInst>(
        static_cast<unsigned>(PseudoOpcode::PSEUDO_CALL),
        std::vector<MOperand>{
            MOperand::create_label(callee_name)  // Function to call
        }
    );
    
    mbb.append(std::move(call_pseudo));
    
    // 3. PSEUDO_CALL_RESULT: Extract return value if needed
    if (call_inst.type() && !call_inst.type()->is_void()) {
        unsigned result_reg = getVirtualRegForValue(&call_inst);
        
        auto result_inst = std::make_unique<MachineInst>(
            static_cast<unsigned>(PseudoOpcode::PSEUDO_CALL_RESULT),
            std::vector<MOperand>{
                MOperand::create_reg(result_reg, true)  // Result register
            }
        );
        
        mbb.append(std::move(result_inst));
    }
    
    stats_.num_calls_lowered++;
    stats_.num_pseudos_created += 3;  // Setup + Call + Result (if applicable)
    
    return true;
}

bool TypeLowering::lowerReturnInstruction(const ReturnInst& ret_inst, MachineBasicBlock& mbb) {
    MO_DEBUG("Lowering return instruction");
    
    // 1. PSEUDO_RET_SETUP: Setup return value if present
    if (ret_inst.operands().size() > 0) {
        unsigned ret_val_reg = getVirtualRegForValue(ret_inst.operand(0));
        
        auto setup_inst = std::make_unique<MachineInst>(
            static_cast<unsigned>(PseudoOpcode::PSEUDO_RET_SETUP),
            std::vector<MOperand>{
                MOperand::create_reg(ret_val_reg, false)  // Return value register
            }
        );
        
        mbb.append(std::move(setup_inst));
        stats_.num_pseudos_created++;
    }
    
    // 2. PSEUDO_RET: The actual return
    auto ret_pseudo = std::make_unique<MachineInst>(
        static_cast<unsigned>(PseudoOpcode::PSEUDO_RET),
        std::vector<MOperand>{}
    );
    
    mbb.append(std::move(ret_pseudo));
    
    stats_.num_returns_lowered++;
    stats_.num_pseudos_created++;
    
    return true;
}

unsigned TypeLowering::getVirtualRegForValue(const Value* value) {
    auto it = ir_value_to_vreg_.find(value);
    if (it != ir_value_to_vreg_.end()) {
        return it->second;
    }
    
    unsigned vreg = next_virtual_reg_++;
    ir_value_to_vreg_[value] = vreg;
    return vreg;
}

} // namespace codegen