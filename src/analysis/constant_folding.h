#pragma once

#include "../ir.h"
#include "../ir_builder.h"
#include "../lexer.h"
#include <unordered_set>
#include <vector>
#include <optional>

namespace analysis {

/**
 * Constant Folding Pass
 * 
 * This pass performs compile-time evaluation of constant expressions by:
 * 1. Identifying binary operations with constant operands
 * 2. Evaluating the operations at compile time
 * 3. Replacing the operations with constant values
 * 4. Cleaning up dead instructions
 * 
 * This reduces code size and potentially improves runtime performance.
 */
class ConstantFoldingPass {
public:
    explicit ConstantFoldingPass(Function& function);
    
    /**
     * Run the constant folding transformation on the function
     * Returns true if any changes were made
     */
    bool run();
    
    /**
     * Get statistics about the transformation
     */
    struct Stats {
        size_t num_binary_ops_folded = 0;
        size_t num_unary_ops_folded = 0;
        size_t num_cast_ops_folded = 0;
        size_t num_constants_created = 0;
    };
    
    const Stats& getStats() const { return stats_; }

private:
    Function* function_;
    IRBuilder builder_;
    Stats stats_;
    
    // Instructions to be deleted after transformation
    std::vector<Instruction*> to_delete_;
    
    // Step 1: Find and fold constant expressions
    void foldConstants();
    
    // Step 2: Clean up dead instructions
    void cleanup();
    
    // Helper: Try to fold a binary operation with constant operands
    bool tryFoldBinaryOp(BinaryInst* binary_inst);
    
    // Helper: Try to fold a unary operation with constant operand
    bool tryFoldUnaryOp(UnaryInst* unary_inst);
    
    // Helper: Try to fold a cast operation with constant operand
    bool tryFoldCastOp(CastInst* cast_inst);
    
    // Helper: Evaluate binary operation on integer constants
    std::optional<int64_t> evaluateIntBinaryOp(Opcode op, int64_t lhs, int64_t rhs);
    
    // Helper: Evaluate binary operation on float constants
    std::optional<double> evaluateFloatBinaryOp(Opcode op, double lhs, double rhs);
    
    // Helper: Evaluate unary operation on constant
    std::optional<int64_t> evaluateIntUnaryOp(Opcode op, int64_t operand);
    
    // Helper: Evaluate unary operation on float constant
    std::optional<double> evaluateFloatUnaryOp(Opcode op, double operand);
    
    // Helper: Replace all uses of old_value with new_value
    void replaceAllUsesWith(Value* old_value, Value* new_value);
};

} // namespace analysis