#include "constant_folding.h"
#include "../ir.h"
#include "../lexer.h"
#include "../mo_debug.h"
#include <climits>

namespace analysis {

ConstantFoldingPass::ConstantFoldingPass(Function& function) 
    : function_(&function), builder_(function.parent_module()) {}

bool ConstantFoldingPass::run() {
    MO_DEBUG("Running constant folding pass on function %s", function_->name().c_str());
    
    stats_ = Stats{}; // Reset stats
    to_delete_.clear();
    
    foldConstants();
    cleanup();
    
    bool changed = (stats_.num_binary_ops_folded > 0 || 
                   stats_.num_unary_ops_folded > 0 || 
                   stats_.num_cast_ops_folded > 0);
    
    if (changed) {
        MO_DEBUG("Constant folding completed: %zu binary ops, %zu unary ops, %zu cast ops folded", 
                 stats_.num_binary_ops_folded, stats_.num_unary_ops_folded, stats_.num_cast_ops_folded);
    }
    
    return changed;
}

void ConstantFoldingPass::foldConstants() {
    for (auto& block : function_->basic_blocks()) {
        for (auto& inst : *block) {
            if (auto binary_inst = dynamic_cast<BinaryInst*>(&inst)) {
                if (tryFoldBinaryOp(binary_inst)) {
                    to_delete_.push_back(binary_inst);
                }
            } else if (auto unary_inst = dynamic_cast<UnaryInst*>(&inst)) {
                if (tryFoldUnaryOp(unary_inst)) {
                    to_delete_.push_back(unary_inst);
                }
            } else if (auto cast_inst = dynamic_cast<CastInst*>(&inst)) {
                if (tryFoldCastOp(cast_inst)) {
                    to_delete_.push_back(cast_inst);
                }
            }
        }
    }
}

void ConstantFoldingPass::cleanup() {
    for (Instruction* inst : to_delete_) {
        if (inst->users().empty()) {
            // Safe to delete if no users
            // Note: In a complete implementation, we'd need proper instruction removal
            // For now, we'll just mark them as folded in statistics
        }
    }
}

bool ConstantFoldingPass::tryFoldBinaryOp(BinaryInst* binary_inst) {
    auto lhs_const = dynamic_cast<ConstantInt*>(binary_inst->left());
    auto rhs_const = dynamic_cast<ConstantInt*>(binary_inst->right());
    
    // Check for integer constant folding
    if (lhs_const && rhs_const) {
        auto result = evaluateIntBinaryOp(binary_inst->opcode(), 
                                         lhs_const->value(), 
                                         rhs_const->value());
        if (result) {
            // Create new constant and replace uses
            auto result_type = binary_inst->type();
            auto new_const = function_->parent_module()->get_constant_int(
                dynamic_cast<IntegerType*>(result_type), *result);
            replaceAllUsesWith(binary_inst, new_const);
            stats_.num_binary_ops_folded++;
            stats_.num_constants_created++;
            
            MO_DEBUG("Folded binary op: %lld op %lld = %lld", 
                     lhs_const->value(), 
                     rhs_const->value(), *result);
            return true;
        }
    }
    
    // Check for float constant folding
    auto lhs_float = dynamic_cast<ConstantFP*>(binary_inst->left());
    auto rhs_float = dynamic_cast<ConstantFP*>(binary_inst->right());
    
    if (lhs_float && rhs_float) {
        auto result = evaluateFloatBinaryOp(binary_inst->opcode(), 
                                           lhs_float->value(), 
                                           rhs_float->value());
        if (result) {
            auto result_type = binary_inst->type();
            auto new_const = function_->parent_module()->get_constant_fp(
                dynamic_cast<FloatType*>(result_type), *result);
            replaceAllUsesWith(binary_inst, new_const);
            stats_.num_binary_ops_folded++;
            stats_.num_constants_created++;
            
            MO_DEBUG("Folded float binary op: %f op %f = %f", 
                     lhs_float->value(), 
                     rhs_float->value(), *result);
            return true;
        }
    }
    
    return false;
}

bool ConstantFoldingPass::tryFoldUnaryOp(UnaryInst* unary_inst) {
    auto operand_const = dynamic_cast<ConstantInt*>(unary_inst->get_operand());
    
    if (operand_const) {
        auto result = evaluateIntUnaryOp(unary_inst->opcode(), operand_const->value());
        if (result) {
            auto result_type = unary_inst->type();
            auto new_const = function_->parent_module()->get_constant_int(
                dynamic_cast<IntegerType*>(result_type), *result);
            replaceAllUsesWith(unary_inst, new_const);
            stats_.num_unary_ops_folded++;
            stats_.num_constants_created++;
            
            MO_DEBUG("Folded unary op: %lld = %lld", 
                     operand_const->value(), *result);
            return true;
        }
    }
    
    // Check for float unary operations
    auto operand_float = dynamic_cast<ConstantFP*>(unary_inst->get_operand());
    if (operand_float) {
        auto result = evaluateFloatUnaryOp(unary_inst->opcode(), operand_float->value());
        if (result) {
            auto result_type = unary_inst->type();
            auto new_const = function_->parent_module()->get_constant_fp(
                dynamic_cast<FloatType*>(result_type), *result);
            replaceAllUsesWith(unary_inst, new_const);
            stats_.num_unary_ops_folded++;
            stats_.num_constants_created++;
            
            MO_DEBUG("Folded float unary op: %f = %f", 
                     operand_float->value(), *result);
            return true;
        }
    }
    
    return false;
}

bool ConstantFoldingPass::tryFoldCastOp(CastInst* cast_inst) {
    // Simple cast folding - if casting a constant, compute the result
    if (auto int_const = dynamic_cast<ConstantInt*>(cast_inst->operand(0))) {
        // For now, just handle identity casts or safe conversions
        // A more complete implementation would handle all cast types
        if (cast_inst->type() == int_const->type()) {
            // Identity cast - just replace with the operand
            replaceAllUsesWith(cast_inst, int_const);
            stats_.num_cast_ops_folded++;
            
            MO_DEBUG("Folded identity cast");
            return true;
        }
    }
    
    return false;
}

std::optional<int64_t> ConstantFoldingPass::evaluateIntBinaryOp(Opcode op, int64_t lhs, int64_t rhs) {
    switch (op) {
        case Opcode::Add:
            return lhs + rhs;
        case Opcode::Sub:
            return lhs - rhs;
        case Opcode::Mul:
            return lhs * rhs;
        case Opcode::SDiv:
            if (rhs == 0) return std::nullopt; // Division by zero
            return lhs / rhs;
        case Opcode::UDiv:
            if (rhs == 0) return std::nullopt; // Division by zero
            return static_cast<uint64_t>(lhs) / static_cast<uint64_t>(rhs);
        case Opcode::SRem:
            if (rhs == 0) return std::nullopt; // Modulo by zero
            return lhs % rhs;
        case Opcode::URem:
            if (rhs == 0) return std::nullopt; // Modulo by zero
            return static_cast<uint64_t>(lhs) % static_cast<uint64_t>(rhs);
        // Add more operations as needed
        default:
            return std::nullopt;
    }
}

std::optional<double> ConstantFoldingPass::evaluateFloatBinaryOp(Opcode op, double lhs, double rhs) {
    switch (op) {
        case Opcode::Add:
            return lhs + rhs;
        case Opcode::Sub:
            return lhs - rhs;
        case Opcode::Mul:
            return lhs * rhs;
        case Opcode::SDiv:  // Division works the same for floats
        case Opcode::UDiv:
            if (rhs == 0.0) return std::nullopt; // Division by zero
            return lhs / rhs;
        // Add more float operations as needed
        default:
            return std::nullopt;
    }
}

std::optional<int64_t> ConstantFoldingPass::evaluateIntUnaryOp(Opcode op, int64_t operand) {
    switch (op) {
        case Opcode::Neg:
            return -operand;
        case Opcode::Not:
            return operand == 0 ? 1 : 0;
        // Add more unary operations as needed
        default:
            return std::nullopt;
    }
}

std::optional<double> ConstantFoldingPass::evaluateFloatUnaryOp(Opcode op, double operand) {
    switch (op) {
        case Opcode::FNeg:
            return -operand;
        // Add more float unary operations as needed
        default:
            return std::nullopt;
    }
}

void ConstantFoldingPass::replaceAllUsesWith(Value* old_value, Value* new_value) {
    // Manually iterate through users since there's no replace_all_uses_with
    for (User* user : old_value->users()) {
        for (unsigned i = 0; i < user->operands().size(); ++i) {
            if (user->operand(i) == old_value) {
                user->set_operand(i, new_value);
            }
        }
    }
}

} // namespace analysis