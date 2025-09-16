// frame_lowering.cc - Implementation of frame lowering pass
#include "frame_lowering.h"
#include "../mo_debug.h"
#include "../targets/riscv_target.h"
#include <algorithm>

namespace codegen {

//===----------------------------------------------------------------------===//
// FrameLowering Implementation  
//===----------------------------------------------------------------------===//

FrameLowering::FrameLowering(const TargetRegisterInfo* reg_info, const TargetInstInfo* inst_info)
    : reg_info_(reg_info), inst_info_(inst_info) {
    MO_ASSERT(reg_info && inst_info, "FrameLowering requires valid register and instruction info");
}

bool FrameLowering::processFunction(MachineFunction& machine_func) {
    MO_DEBUG("Starting frame lowering for function");
    
    // Set current context
    current_machine_func_ = &machine_func;
    vreg_to_spill_slot_.clear();
    next_temp_vreg_ = 2000;
    
    // Step 1: Insert spill code (loads and stores) for spilled registers
    if (!insertSpillCode(machine_func)) {
        MO_DEBUG("Failed to insert spill code");
        return false;
    }
    
    // Step 2: Run register allocation again for temporary registers
    if (!allocateTemporaryRegisters(machine_func)) {
        MO_DEBUG("Failed to allocate temporary registers");
        return false;
    }
    
    // Step 3: Generate prologue and epilogue with final frame size
    if (!generatePrologue(machine_func)) {
        MO_DEBUG("Failed to generate prologue");
        return false;
    }
    
    if (!generateEpilogue(machine_func)) {
        MO_DEBUG("Failed to generate epilogue");
        return false;
    }
    
    // Update statistics
    stats_.total_frame_size = calculateFrameSize(machine_func);
    stats_.num_spill_slots = vreg_to_spill_slot_.size();
    
    MO_DEBUG("Frame lowering completed: %zu loads, %zu stores, %zu temp vregs, %zu frame size",
             stats_.num_spill_loads_inserted, stats_.num_spill_stores_inserted,
             stats_.num_temp_vregs_created, stats_.total_frame_size);
    
    return true;
}

bool FrameLowering::insertSpillCode(MachineFunction& machine_func) {
    MO_DEBUG("Inserting spill code");
    
    // Process each basic block
    for (auto& mbb : machine_func.basic_blocks()) {
        if (!processBasicBlock(*mbb)) {
            MO_DEBUG("Failed to process basic block");
            return false;
        }
    }
    
    return true;
}

bool FrameLowering::processBasicBlock(MachineBasicBlock& mbb) {
    // We need to iterate carefully because we'll be inserting instructions
    auto it = mbb.begin();
    while (it != mbb.end()) {
        auto current_it = it;
        ++it;  // Move to next instruction before potentially invalidating current iterator
        
        if (!processInstruction(mbb, current_it)) {
            MO_DEBUG("Failed to process instruction");
            return false;
        }
    }
    
    return true;
}

bool FrameLowering::processInstruction(MachineBasicBlock& mbb, MachineBasicBlock::iterator inst_it) {
    MachineInst* inst = inst_it->get();
    
    // Check each operand for spilled virtual registers
    for (size_t i = 0; i < inst->operands().size(); i++) {
        const MOperand& operand = inst->operand(i);
        
        if (!operand.is_reg()) {
            continue;
        }
        
        unsigned vreg = operand.reg();
        
        // Check if this virtual register was spilled
        // For now, we'll use a simple heuristic: vregs >= 1000 are considered potentially spilled
        // In a real implementation, this information would come from the register allocator
        if (vreg >= 1000 && vreg < 2000) {
            // This is a virtual register that might be spilled
            // Get the frame slot for this register
            int slot = getSpillSlot(vreg);
            if (slot == -1) {
                // Create a new spill slot if needed
                slot = current_machine_func_->create_register_spill_slot(vreg, 
                    reg_info_->get_reg_class(reg_info_->get_suitable_reg_class(vreg))->id);
                vreg_to_spill_slot_[vreg] = slot;
            }
            
            // Create temporary virtual register
            unsigned temp_vreg = createTempVirtualRegister(reg_info_->get_suitable_reg_class(vreg));
            
            if (operand.is_def()) {
                // This is a definition - insert store after the instruction
                if (!insertSpillStore(mbb, std::next(inst_it), vreg, temp_vreg)) {
                    return false;
                }
                
                // Replace the operand with the temporary register
                inst->operand(i) = MOperand::create_reg(temp_vreg, true);
                
            } else {
                // This is a use - insert load before the instruction
                if (!insertSpillLoad(mbb, inst_it, vreg, temp_vreg)) {
                    return false;
                }
                
                // Replace the operand with the temporary register
                inst->operand(i) = MOperand::create_reg(temp_vreg, false);
            }
        }
    }
    
    return true;
}

bool FrameLowering::insertSpillLoad(MachineBasicBlock& mbb, MachineBasicBlock::iterator insert_pos,
                                   unsigned spilled_vreg, unsigned temp_vreg) {
    MO_DEBUG("Inserting spill load for vreg %u into temp vreg %u", spilled_vreg, temp_vreg);
    
    int slot = getSpillSlot(spilled_vreg);
    if (slot == -1) {
        MO_DEBUG("No spill slot found for vreg %u", spilled_vreg);
        return false;
    }
    
    // Create a load instruction from the stack slot
    // This is target-specific, but we'll create a pseudo-instruction for now
    auto load_inst = std::make_unique<MachineInst>(
        static_cast<unsigned>(::Opcode::Load),  // Use IR opcode for now
        std::vector<MOperand>{
            MOperand::create_reg(temp_vreg, true),          // def: temporary register
            MOperand::create_frame_index(slot)              // use: frame slot
        }
    );
    
    mbb.insert(insert_pos, std::move(load_inst));
    stats_.num_spill_loads_inserted++;
    
    return true;
}

bool FrameLowering::insertSpillStore(MachineBasicBlock& mbb, MachineBasicBlock::iterator insert_pos,
                                    unsigned spilled_vreg, unsigned temp_vreg) {
    MO_DEBUG("Inserting spill store for vreg %u from temp vreg %u", spilled_vreg, temp_vreg);
    
    int slot = getSpillSlot(spilled_vreg);
    if (slot == -1) {
        MO_DEBUG("No spill slot found for vreg %u", spilled_vreg);
        return false;
    }
    
    // Create a store instruction to the stack slot
    // This is target-specific, but we'll create a pseudo-instruction for now
    auto store_inst = std::make_unique<MachineInst>(
        static_cast<unsigned>(::Opcode::Store),  // Use IR opcode for now
        std::vector<MOperand>{
            MOperand::create_reg(temp_vreg, false),         // use: temporary register
            MOperand::create_frame_index(slot)              // use: frame slot
        }
    );
    
    mbb.insert(insert_pos, std::move(store_inst));
    stats_.num_spill_stores_inserted++;
    
    return true;
}

unsigned FrameLowering::createTempVirtualRegister(unsigned reg_class) {
    unsigned temp_vreg = next_temp_vreg_++;
    
    // Register the temporary virtual register with the machine function
    current_machine_func_->create_vreg(reg_class, 4);  // Assume 4-byte registers
    
    stats_.num_temp_vregs_created++;
    return temp_vreg;
}

int FrameLowering::getSpillSlot(unsigned spilled_vreg) {
    auto it = vreg_to_spill_slot_.find(spilled_vreg);
    if (it != vreg_to_spill_slot_.end()) {
        return it->second;
    }
    return -1;
}

bool FrameLowering::generatePrologue(MachineFunction& machine_func) {
    MO_DEBUG("Generating function prologue");
    
    // Find the entry basic block
    if (machine_func.basic_blocks().empty()) {
        MO_DEBUG("No basic blocks in function");
        return false;
    }
    
    MachineBasicBlock& entry_bb = *machine_func.basic_blocks()[0];
    
    // Calculate total frame size needed
    size_t frame_size = calculateFrameSize(machine_func);
    
    if (frame_size > 0) {
        // Insert stack pointer adjustment at the beginning of the entry block
        // This is target-specific; for now we'll use a pseudo-instruction
        auto sp_adjust_inst = std::make_unique<MachineInst>(
            static_cast<unsigned>(::Opcode::Sub),  // Stack grows downward
            std::vector<MOperand>{
                MOperand::create_reg(static_cast<unsigned>(RISCV::SP), true),   // def: sp
                MOperand::create_reg(static_cast<unsigned>(RISCV::SP), false),  // use: sp
                MOperand::create_imm(static_cast<int64_t>(frame_size))          // immediate: frame size
            }
        );
        
        entry_bb.insert(entry_bb.begin(), std::move(sp_adjust_inst));
        MO_DEBUG("Inserted prologue with frame size %zu", frame_size);
    }
    
    return true;
}

bool FrameLowering::generateEpilogue(MachineFunction& machine_func) {
    MO_DEBUG("Generating function epilogue");
    
    size_t frame_size = calculateFrameSize(machine_func);
    
    if (frame_size == 0) {
        return true;  // No frame adjustment needed
    }
    
    // Insert stack pointer restoration before each return instruction
    for (auto& mbb : machine_func.basic_blocks()) {
        for (auto it = mbb->begin(); it != mbb->end(); ++it) {
            MachineInst* inst = it->get();
            
            // Check if this is a return instruction
            if (inst->opcode() == static_cast<unsigned>(::Opcode::Ret)) {
                // Insert stack pointer restoration before the return
                auto sp_restore_inst = std::make_unique<MachineInst>(
                    static_cast<unsigned>(::Opcode::Add),  // Restore stack pointer
                    std::vector<MOperand>{
                        MOperand::create_reg(static_cast<unsigned>(RISCV::SP), true),   // def: sp
                        MOperand::create_reg(static_cast<unsigned>(RISCV::SP), false),  // use: sp
                        MOperand::create_imm(static_cast<int64_t>(frame_size))          // immediate: frame size
                    }
                );
                
                mbb->insert(it, std::move(sp_restore_inst));
                MO_DEBUG("Inserted epilogue with frame size %zu", frame_size);
            }
        }
    }
    
    return true;
}

size_t FrameLowering::calculateFrameSize(MachineFunction& machine_func) {
    // Calculate the total frame size based on all frame objects
    size_t total_size = 0;
    
    if (machine_func.frame()) {
        total_size = machine_func.frame()->get_total_frame_size();
    }
    
    // Add space for spilled registers (each spill slot is typically register-sized)
    total_size += vreg_to_spill_slot_.size() * 4;  // Assume 4-byte spill slots
    
    // Align to stack alignment (typically 16 bytes)
    total_size = (total_size + 15) & ~15;
    
    return total_size;
}

bool FrameLowering::allocateTemporaryRegisters(MachineFunction& machine_func) {
    MO_DEBUG("Allocating temporary registers");
    
    // For this initial implementation, we'll use a simple greedy allocator
    // that assigns the first available register from each register class
    
    // This is a placeholder implementation
    // In a real compiler, we would run a simplified register allocator here
    // or extend the existing LSRA to handle only the temporary registers
    
    MO_DEBUG("Temporary register allocation completed (placeholder implementation)");
    return true;
}

} // namespace codegen