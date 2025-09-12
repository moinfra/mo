#include "calling_convention.h"
#include "../targets/arm64_target.h"
#include "../targets/riscv_target.h"
#include <algorithm>

using namespace ARM64;
using namespace RISCV;

// ARM64 AAPCS64 Calling Convention
class AAPCS64CallingConvention : public CallingConvention {
private:
    const TargetRegisterInfo* target_reg_info_;
    
public:
    explicit AAPCS64CallingConvention(const TargetRegisterInfo* tri) 
        : target_reg_info_(tri) {}
    
    CallingConventionID getId() const override {
        return CallingConventionID::AAPCS64;
    }
    
    std::vector<ArgumentLocation> getArgumentLocations(
        const std::vector<Type*>& arg_types) const override {
        
        std::vector<ArgumentLocation> locations;
        unsigned gpr_count = 0;   // General purpose register count  
        unsigned fpr_count = 0;   // Floating point register count
        unsigned stack_offset = 0;
        
        // ARM64 AAPCS64: First 8 integer args in X0-X7, first 8 FP args in V0-V7
        for (size_t i = 0; i < arg_types.size(); ++i) {
            ArgumentLocation loc;
            Type* arg_type = arg_types[i];
            loc.size = getTypeSize(arg_type);
            
            if (isFloatingPointType(arg_type) && fpr_count < 8) {
                // Floating point arguments go in V0-V7 (SIMD/FP registers)
                loc.type = ArgumentLocation::Type::Register;
                loc.reg_id = V0 + fpr_count;
                fpr_count++;
            } else if (isIntegerType(arg_type) && gpr_count < 8) {
                // Integer arguments go in X0-X7
                loc.type = ArgumentLocation::Type::Register;
                loc.reg_id = X0 + gpr_count;
                gpr_count++;
            } else if (shouldPassByValue(arg_type) && getTypeSize(arg_type) <= 16) {
                // Small aggregates can be passed in registers
                if (gpr_count < 8) {
                    loc.type = ArgumentLocation::Type::Register;
                    loc.reg_id = X0 + gpr_count;
                    gpr_count += (loc.size + 7) / 8; // Round up to register units
                } else {
                    loc.type = ArgumentLocation::Type::Stack;
                    loc.stack_offset = stack_offset;
                    stack_offset += alignUp(loc.size, getTypeAlignment(arg_type));
                }
            } else {
                // Large types or remaining args go on stack
                loc.type = ArgumentLocation::Type::Stack;
                loc.stack_offset = stack_offset;
                stack_offset += alignUp(loc.size, getTypeAlignment(arg_type));
            }
            
            locations.push_back(loc);
        }
        
        return locations;
    }
    
    ArgumentLocation getReturnLocation(Type* return_type) const override {
        ArgumentLocation loc;
        loc.type = ArgumentLocation::Type::Register;
        loc.reg_id = X0;  // Return in X0
        loc.size = 8;
        return loc;
    }
    
    std::vector<unsigned> getCallerSavedRegisters() const override {
        // ARM64 caller-saved: X0-X18, X30 (LR)
        return {X0, X1, X2, X3, X4,
                X5, X6, X7, X8, X9,
                X10, X11, X12, X13, X14,
                X15, X16, X17, X18, X30};
    }
    
    std::vector<unsigned> getCalleeSavedRegisters() const override {
        // ARM64 callee-saved: X19-X29
        return {X19, X20, X21, X22, X23,
                X24, X25, X26, X27, X28, X29};
    }
    
    unsigned getStackAlignment() const override {
        return 16; // ARM64 requires 16-byte stack alignment
    }
    
    unsigned getCallFrameAlignment() const override {
        return 16; // ARM64 function call frames must be 16-byte aligned
    }
    
    bool shouldPassByValue(Type* type) const override {
        if (!type || type->is_void()) return false;
        
        // Pass basic types by value
        if (isIntegerType(type) || isFloatingPointType(type)) {
            return true;
        }
        
        // Small structs (<=16 bytes) can be passed by value
        if (isAggregateType(type)) {
            return getTypeSize(type) <= 16;
        }
        
        return false;
    }
    
    unsigned getTypeSize(Type* type) const override {
        if (!type || type->is_void()) return 0;
        
        if (auto int_type = dynamic_cast<IntegerType*>(type)) {
            return (int_type->bit_width() + 7) / 8; // Convert bits to bytes
        }
        
        if (auto float_type = dynamic_cast<FloatType*>(type)) {
            switch (float_type->bit_width()) {
                case 32: return 4;  // f32
                case 64: return 8;  // f64
                default: return 8;  // Default to 64-bit
            }
        }
        
        if (dynamic_cast<PointerType*>(type)) {
            return 8; // 64-bit pointers
        }
        
        // For aggregate types, we'd need to calculate the layout
        // For now, return a reasonable default
        return 8;
    }
    
    unsigned getTypeAlignment(Type* type) const override {
        if (!type || type->is_void()) return 1;
        
        if (auto int_type = dynamic_cast<IntegerType*>(type)) {
            unsigned size = (int_type->bit_width() + 7) / 8;
            return std::min(size, 8u); // Max alignment is 8 bytes
        }
        
        if (auto float_type = dynamic_cast<FloatType*>(type)) {
            return getTypeSize(type); // Float alignment == size
        }
        
        if (dynamic_cast<PointerType*>(type)) {
            return 8; // Pointer alignment
        }
        
        return 8; // Default alignment
    }
    
    bool supportsVarArgs() const override {
        return true; // ARM64 AAPCS64 supports variadic functions
    }

private:
    bool isIntegerType(Type* type) const {
        return dynamic_cast<IntegerType*>(type) != nullptr;
    }
    
    bool isFloatingPointType(Type* type) const {
        return dynamic_cast<FloatType*>(type) != nullptr;
    }
    
    bool isAggregateType(Type* type) const {
        return dynamic_cast<StructType*>(type) != nullptr ||
               dynamic_cast<ArrayType*>(type) != nullptr;
    }
    
    // Utility function to align a value up to the next multiple of alignment
    static unsigned alignUp(unsigned value, unsigned alignment) {
        return (value + alignment - 1) & ~(alignment - 1);
    }
};

// RISC-V Calling Convention
class RISCVCallingConvention : public CallingConvention {
private:
    const TargetRegisterInfo* target_reg_info_;
    
public:
    explicit RISCVCallingConvention(const TargetRegisterInfo* tri) 
        : target_reg_info_(tri) {}
    
    CallingConventionID getId() const override {
        return CallingConventionID::RISCV;
    }
    
    std::vector<ArgumentLocation> getArgumentLocations(
        const std::vector<Type*>& arg_types) const override {
        
        std::vector<ArgumentLocation> locations;
        unsigned gpr_count = 0;   // General purpose register count
        unsigned fpr_count = 0;   // Floating point register count  
        unsigned stack_offset = 0;
        
        // RISC-V: First 8 integer args in a0-a7, first 8 FP args in fa0-fa7
        for (size_t i = 0; i < arg_types.size(); ++i) {
            ArgumentLocation loc;
            Type* arg_type = arg_types[i];
            loc.size = getTypeSize(arg_type);
            
            if (isFloatingPointType(arg_type) && fpr_count < 8) {
                // Floating point arguments go in fa0-fa7 (f10-f17)
                loc.type = ArgumentLocation::Type::Register;
                loc.reg_id = Reg::F10 + fpr_count; // fa0 = f10, fa1 = f11, etc.
                fpr_count++;
            } else if (isIntegerType(arg_type) && gpr_count < 8) {
                // Integer arguments go in a0-a7 (x10-x17)
                loc.type = ArgumentLocation::Type::Register;
                loc.reg_id = Reg::A0 + gpr_count; // a0, a1, a2, etc.
                gpr_count++;
            } else if (shouldPassByValue(arg_type) && getTypeSize(arg_type) <= 16) {
                // Small aggregates can be passed in registers (RISC-V specific rules)
                if (gpr_count < 8) {
                    loc.type = ArgumentLocation::Type::Register;
                    loc.reg_id = Reg::A0 + gpr_count;
                    gpr_count += (loc.size + 7) / 8; // Round up to register units
                } else {
                    loc.type = ArgumentLocation::Type::Stack;
                    loc.stack_offset = stack_offset;
                    stack_offset += alignUp(loc.size, getTypeAlignment(arg_type));
                }
            } else {
                // Large types or remaining args go on stack
                loc.type = ArgumentLocation::Type::Stack;
                loc.stack_offset = stack_offset;
                stack_offset += alignUp(loc.size, getTypeAlignment(arg_type));
            }
            
            locations.push_back(loc);
        }
        
        return locations;
    }
    
    ArgumentLocation getReturnLocation(Type* return_type) const override {
        ArgumentLocation loc;
        if (isFloatingPointType(return_type)) {
            loc.type = ArgumentLocation::Type::Register;
            loc.reg_id = Reg::F10; // fa0 register for float returns
        } else {
            loc.type = ArgumentLocation::Type::Register;
            loc.reg_id = Reg::A0; // a0 register for integer returns
        }
        loc.size = getTypeSize(return_type);
        return loc;
    }
    
    std::vector<unsigned> getCallerSavedRegisters() const override {
        return {1, 5, 6, 7, 10, 11, 12, 13, 14, 15, 16, 17, 28, 29, 30, 31}; // RISC-V caller-saved
    }
    
    std::vector<unsigned> getCalleeSavedRegisters() const override {
        return {2, 8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27}; // RISC-V callee-saved
    }
    
    unsigned getStackAlignment() const override {
        return 16; // RISC-V stack alignment
    }
    
    unsigned getCallFrameAlignment() const override {
        return 16; // RISC-V function call frames must be 16-byte aligned
    }
    
    bool shouldPassByValue(Type* type) const override {
        if (!type || type->is_void()) return false;
        
        // Pass basic types by value
        if (isIntegerType(type) || isFloatingPointType(type)) {
            return true;
        }
        
        // Small structs can be passed by value (RISC-V allows up to 2*XLEN bytes)
        if (isAggregateType(type)) {
            return getTypeSize(type) <= 16; // Assume 64-bit RISC-V (2*8 = 16)
        }
        
        return false;
    }
    
    unsigned getTypeSize(Type* type) const override {
        if (!type || type->is_void()) return 0;
        
        if (auto int_type = dynamic_cast<IntegerType*>(type)) {
            return (int_type->bit_width() + 7) / 8; // Convert bits to bytes
        }
        
        if (auto float_type = dynamic_cast<FloatType*>(type)) {
            switch (float_type->bit_width()) {
                case 32: return 4;  // f32
                case 64: return 8;  // f64
                default: return 8;  // Default to 64-bit
            }
        }
        
        if (dynamic_cast<PointerType*>(type)) {
            return 8; // 64-bit pointers on RV64
        }
        
        return 8; // Default for unknown types
    }
    
    unsigned getTypeAlignment(Type* type) const override {
        if (!type || type->is_void()) return 1;
        
        if (auto int_type = dynamic_cast<IntegerType*>(type)) {
            unsigned size = (int_type->bit_width() + 7) / 8;
            return std::min(size, 8u); // Max alignment is 8 bytes on RV64
        }
        
        if (auto float_type = dynamic_cast<FloatType*>(type)) {
            return getTypeSize(type); // Float alignment == size
        }
        
        if (dynamic_cast<PointerType*>(type)) {
            return 8; // Pointer alignment
        }
        
        return 8; // Default alignment
    }
    
    bool supportsVarArgs() const override {
        return true; // RISC-V supports variadic functions
    }

private:
    bool isIntegerType(Type* type) const {
        return dynamic_cast<IntegerType*>(type) != nullptr;
    }
    
    bool isFloatingPointType(Type* type) const {
        return dynamic_cast<FloatType*>(type) != nullptr;
    }
    
    bool isAggregateType(Type* type) const {
        return dynamic_cast<StructType*>(type) != nullptr ||
               dynamic_cast<ArrayType*>(type) != nullptr;
    }
    
    // Utility function to align a value up to the next multiple of alignment
    static unsigned alignUp(unsigned value, unsigned alignment) {
        return (value + alignment - 1) & ~(alignment - 1);
    }
};

// Factory implementations
std::unique_ptr<CallingConvention> CallingConvention::create(
    CallingConventionID id, 
    const TargetRegisterInfo* target_reg_info) {
    
    switch (id) {
        case CallingConventionID::AAPCS64:
            return std::make_unique<AAPCS64CallingConvention>(target_reg_info);
        case CallingConventionID::RISCV:
            return std::make_unique<RISCVCallingConvention>(target_reg_info);
        default:
            return nullptr;
    }
}

std::unique_ptr<CallingConvention> CallingConventionFactory::createForTarget(
    const std::string& target_name) {
    
    if (target_name == "arm64" || target_name == "aarch64") {
        return CallingConvention::create(CallingConventionID::AAPCS64, nullptr);
    } else if (target_name == "riscv64" || target_name == "riscv") {
        return CallingConvention::create(CallingConventionID::RISCV, nullptr);
    }
    
    return nullptr;
}

std::unique_ptr<CallingConvention> CallingConventionFactory::createById(
    CallingConventionID id,
    const TargetRegisterInfo* target_reg_info) {
    
    return CallingConvention::create(id, target_reg_info);
}