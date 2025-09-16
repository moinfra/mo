// type_lowering.h - Type lowering pass for instruction selection
#pragma once

#include "../ir.h"
#include "../machine.h"
#include <memory>
#include <map>

namespace codegen {

/// TypeLowering - First stage of two-stage instruction selection
/// 
/// This pass converts IR instructions into pseudo-instructions that are
/// closer to target machine instructions but still target-independent.
/// It handles complex operations like calling conventions without target-specific details.
class TypeLowering {
public:
    explicit TypeLowering(Module& module);
    
    /// Lower a function's IR to pseudo-instructions
    /// @param ir_func The IR function to lower
    /// @param machine_func The target MachineFunction to populate with pseudo-instructions
    /// @return True if lowering succeeded, false on error
    bool lowerFunction(const Function& ir_func, MachineFunction& machine_func);
    
    /// Get statistics about the lowering process
    struct Stats {
        size_t num_calls_lowered = 0;
        size_t num_returns_lowered = 0;
        size_t num_pseudos_created = 0;
    };
    
    const Stats& getStats() const { return stats_; }

private:
    Module& module_;
    Stats stats_;
    
    // Current context during lowering
    MachineFunction* current_machine_func_ = nullptr;
    std::map<const Value*, unsigned> ir_value_to_vreg_;
    unsigned next_virtual_reg_ = 1000;
    
    /// Lower a single basic block
    bool lowerBasicBlock(const BasicBlock& ir_bb, MachineBasicBlock& mbb);
    
    /// Lower a single instruction
    bool lowerInstruction(const Instruction& ir_inst, MachineBasicBlock& mbb);
    
    /// Lower Call instruction to pseudo-instruction sequence
    bool lowerCallInstruction(const CallInst& call_inst, MachineBasicBlock& mbb);
    
    /// Lower Return instruction to pseudo-instruction sequence
    bool lowerReturnInstruction(const ReturnInst& ret_inst, MachineBasicBlock& mbb);
    
    /// Get or create virtual register for an IR value
    unsigned getVirtualRegForValue(const Value* value);
};

/// Pseudo-instruction opcodes for target-independent lowered instructions
enum class PseudoOpcode : unsigned {
    // Calling convention pseudo-instructions
    PSEUDO_CALL_SETUP = 50000,  // Setup arguments for call
    PSEUDO_CALL,                // Actual function call
    PSEUDO_CALL_RESULT,         // Extract call result
    PSEUDO_RET_SETUP,           // Setup return value
    PSEUDO_RET,                 // Actual return
    
    // Memory pseudo-instructions that might be added later
    PSEUDO_LOAD,
    PSEUDO_STORE,
    
    // Arithmetic operations that need special handling
    PSEUDO_BINARY_OP,
    PSEUDO_UNARY_OP
};

} // namespace codegen