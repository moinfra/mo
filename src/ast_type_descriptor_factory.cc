#include "ast_type_descriptor_factory.h"
#include "mo_debug.h"

using namespace ir_types;

std::unique_ptr<TypeDescriptor> ASTTypeDescriptorFactory::create_descriptor(const ast::Type& ast_type) {
    // Check cache first
    auto it = descriptor_cache_.find(&ast_type);
    if (it != descriptor_cache_.end()) {
        // Return a deep copy since we can't return the same unique_ptr twice
        return create_descriptor_impl(ast_type);
    }
    
    auto descriptor = create_descriptor_impl(ast_type);
    
    // We can't cache unique_ptr easily, so we'll just create fresh ones each time
    // This is less efficient but keeps the ownership model simple
    return descriptor;
}

std::unique_ptr<TypeDescriptor> ASTTypeDescriptorFactory::create_descriptor_impl(const ast::Type& ast_type) {
    switch (ast_type.kind()) {
        case ast::Type::Kind::Void:
            return TypeDescriptor::void_type();
            
        case ast::Type::Kind::Int: {
            const auto& int_type = static_cast<const ast::IntegerType&>(ast_type);
            return TypeDescriptor::integer_type(int_type.bit_width(), !int_type.is_unsigned());
        }
        
        case ast::Type::Kind::Float: {
            const auto& float_type = static_cast<const ast::FloatType&>(ast_type);
            return TypeDescriptor::float_type(float_type.bit_width());
        }
        
        case ast::Type::Kind::Pointer: {
            const auto& ptr_type = static_cast<const ast::PointerType&>(ast_type);
            auto pointee_desc = create_descriptor_impl(ptr_type.pointee());
            return TypeDescriptor::pointer_type(std::move(pointee_desc));
        }
        
        case ast::Type::Kind::Array: {
            const auto& arr_type = static_cast<const ast::ArrayType&>(ast_type);
            auto element_desc = create_descriptor_impl(arr_type.element_type());
            return TypeDescriptor::array_type(std::move(element_desc), arr_type.size());
        }
        
        case ast::Type::Kind::Struct: {
            const auto& struct_type = static_cast<const ast::StructType&>(ast_type);
            auto desc = TypeDescriptor::struct_type(struct_type.name());
            
            // Add struct members
            for (size_t i = 0; i < struct_type.member_count(); ++i) {
                const auto& member = struct_type.get_member(i);
                auto member_type_desc = create_descriptor_impl(*member.type);
                desc->members.emplace_back(member.name, std::move(member_type_desc));
            }
            
            return desc;
        }
        
        case ast::Type::Kind::Function: {
            const auto& func_type = static_cast<const ast::FunctionType&>(ast_type);
            auto return_desc = create_descriptor_impl(func_type.return_type());
            auto desc = TypeDescriptor::function_type(std::move(return_desc));
            
            // Add parameter types
            for (const auto& param : func_type.params()) {
                auto param_desc = create_descriptor_impl(*param);
                desc->param_types.push_back(std::move(param_desc));
            }
            
            return desc;
        }
        
        case ast::Type::Kind::Qualified: {
            const auto& qual_type = static_cast<const ast::QualifiedType&>(ast_type);
            auto base_desc = create_descriptor_impl(qual_type.base_type());
            return TypeDescriptor::qualified_type(std::move(base_desc));
        }
        
        case ast::Type::Kind::Alias: {
            const auto& alias_type = static_cast<const ast::AliasType&>(ast_type);
            // For aliases, we need to resolve to the underlying type
            // This might need access to a type resolver, but for now we'll create a placeholder
            MO_WARN("Type alias '%s' not fully supported in descriptor factory", alias_type.name().c_str());
            return TypeDescriptor::placeholder_type();
        }
        
        case ast::Type::Kind::Tuple: {
            const auto& tuple_type = static_cast<const ast::TupleType&>(ast_type);
            auto desc = TypeDescriptor::struct_type(""); // Anonymous struct for tuple
            
            // Add tuple elements as numbered members
            for (size_t i = 0; i < tuple_type.element_types().size(); ++i) {
                auto elem_desc = create_descriptor_impl(*tuple_type.element_types()[i]);
                desc->members.emplace_back(std::to_string(i), std::move(elem_desc));
            }
            
            return desc;
        }
        
        case ast::Type::Kind::Placeholder:
            return TypeDescriptor::placeholder_type();
            
        default:
            MO_ERROR("Unsupported AST type kind in descriptor factory");
            return TypeDescriptor::placeholder_type();
    }
}