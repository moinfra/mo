#pragma once

#include <string>
#include <vector>
#include <cstdint>

// Forward declarations to avoid including ast_type.h
namespace ast {
    class Type;
}

namespace ir_types {

/**
 * Type descriptor - a simplified, machine-oriented representation of types
 * that can be converted from AST types without including AST headers
 */
struct TypeDescriptor {
    enum class Kind : uint8_t {
        Void,
        Integer,
        Float, 
        Pointer,
        Array,
        Struct,
        Function,
        Qualified,  // Wrapper for const/volatile qualifiers - transparent to codegen
        Placeholder
    };
    
    Kind kind;
    
    // Basic type properties
    std::string name;           // For named types (structs, typedefs)
    uint32_t bit_width = 0;     // For integers/floats
    bool is_signed = true;      // For integers
    
    // Composite type properties
    std::unique_ptr<TypeDescriptor> element_type;  // For pointers, arrays
    uint64_t array_size = 0;                       // For arrays
    
    // Struct members
    struct MemberDescriptor {
        std::string name;
        std::unique_ptr<TypeDescriptor> type;
        
        MemberDescriptor(std::string n, std::unique_ptr<TypeDescriptor> t)
            : name(std::move(n)), type(std::move(t)) {}
    };
    std::vector<MemberDescriptor> members;  // For structs
    
    // Function types  
    std::unique_ptr<TypeDescriptor> return_type;    // For functions
    std::vector<std::unique_ptr<TypeDescriptor>> param_types; // For functions
    
    // Constructors for different type kinds
    static std::unique_ptr<TypeDescriptor> void_type() {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Void;
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> integer_type(uint32_t bits, bool signed_) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Integer;
        desc->bit_width = bits;
        desc->is_signed = signed_;
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> float_type(uint32_t bits) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Float;
        desc->bit_width = bits;
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> pointer_type(std::unique_ptr<TypeDescriptor> pointee) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Pointer;
        desc->element_type = std::move(pointee);
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> array_type(std::unique_ptr<TypeDescriptor> element, uint64_t size) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Array;
        desc->element_type = std::move(element);
        desc->array_size = size;
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> struct_type(std::string name) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Struct;
        desc->name = std::move(name);
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> function_type(std::unique_ptr<TypeDescriptor> ret_type) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Function;
        desc->return_type = std::move(ret_type);
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> qualified_type(std::unique_ptr<TypeDescriptor> base) {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Qualified;
        desc->element_type = std::move(base);
        return desc;
    }
    
    static std::unique_ptr<TypeDescriptor> placeholder_type() {
        auto desc = std::make_unique<TypeDescriptor>();
        desc->kind = Kind::Placeholder;
        return desc;
    }
};

/**
 * Abstract interface for converting AST types to type descriptors
 * This allows IRGenerator to work with type descriptors without knowing about AST types
 */
class TypeDescriptorFactory {
public:
    virtual ~TypeDescriptorFactory() = default;
    virtual std::unique_ptr<TypeDescriptor> create_descriptor(const ast::Type& ast_type) = 0;
};

} // namespace ir_types