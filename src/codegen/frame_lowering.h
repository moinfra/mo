// frame_lowering.h - Frame lowering pass for stack frame layout and spill code insertion
#pragma once

#include "../ir.h"
#include "../machine.h"
#include "../reg_alloc.h"
#include <memory>
#include <map>
#include <set>

namespace codegen {

/// FrameLowering - Post-register allocation pass for complete stack frame management
/// 
/// This pass runs after register allocation and handles:
/// 1. Insertion of load/store instructions for spilled registers
/// 2. Generation of prologue and epilogue sequences
/// 3. Final stack pointer adjustments based on total frame size
class FrameLowering {
public:
    explicit FrameLowering(const TargetRegisterInfo* reg_info, const TargetInstInfo* inst_info);
    
    /// Process a machine function after register allocation
    /// @param machine_func The MachineFunction to process
    /// @return True if processing succeeded, false on error
    bool processFunction(MachineFunction& machine_func);
    
    /// Get statistics about the frame lowering process
    struct Stats {
        size_t num_spill_loads_inserted = 0;
        size_t num_spill_stores_inserted = 0;
        size_t num_temp_vregs_created = 0;
        size_t total_frame_size = 0;
        size_t num_spill_slots = 0;
    };
    
    const Stats& getStats() const { return stats_; }

private:
    const TargetRegisterInfo* reg_info_;
    const TargetInstInfo* inst_info_;
    Stats stats_;
    
    // Current context during processing
    MachineFunction* current_machine_func_ = nullptr;
    std::map<unsigned, int> vreg_to_spill_slot_;  // Maps spilled vreg to frame slot
    unsigned next_temp_vreg_ = 2000;  // Start temp vregs from high numbers
    
    /// Process spill code insertion for all basic blocks
    bool insertSpillCode(MachineFunction& machine_func);
    
    /// Process a single basic block for spill code insertion
    bool processBasicBlock(MachineBasicBlock& mbb);
    
    /// Process a single instruction for spill/reload insertion
    bool processInstruction(MachineBasicBlock& mbb, MachineBasicBlock::iterator inst_it);
    
    /// Insert load instruction before a use of spilled register
    /// @param mbb Basic block to insert into
    /// @param insert_pos Position to insert at
    /// @param spilled_vreg The spilled virtual register
    /// @param temp_vreg The temporary register to load into
    /// @return True if insertion succeeded
    bool insertSpillLoad(MachineBasicBlock& mbb, MachineBasicBlock::iterator insert_pos,
                        unsigned spilled_vreg, unsigned temp_vreg);
    
    /// Insert store instruction after a def of spilled register
    /// @param mbb Basic block to insert into
    /// @param insert_pos Position to insert at
    /// @param spilled_vreg The spilled virtual register
    /// @param temp_vreg The temporary register to store from
    /// @return True if insertion succeeded
    bool insertSpillStore(MachineBasicBlock& mbb, MachineBasicBlock::iterator insert_pos,
                         unsigned spilled_vreg, unsigned temp_vreg);
    
    /// Create a new temporary virtual register
    /// @param reg_class Register class for the temporary register
    /// @return New temporary virtual register number
    unsigned createTempVirtualRegister(unsigned reg_class);
    
    /// Get the frame slot index for a spilled virtual register
    /// @param spilled_vreg The spilled virtual register
    /// @return Frame slot index, or -1 if not found
    int getSpillSlot(unsigned spilled_vreg);
    
    /// Generate function prologue with stack pointer adjustment
    bool generatePrologue(MachineFunction& machine_func);
    
    /// Generate function epilogue with stack pointer restoration
    bool generateEpilogue(MachineFunction& machine_func);
    
    /// Calculate total frame size needed
    size_t calculateFrameSize(MachineFunction& machine_func);
    
    /// Run a simplified register allocator for temporary registers
    bool allocateTemporaryRegisters(MachineFunction& machine_func);
};

} // namespace codegen