#pragma once

#include "type_descriptor.h"
#include "ast_type.h"
#include <unordered_map>

/**
 * Concrete implementation of TypeDescriptorFactory that knows about AST types
 * This is the bridge between AST types and IR type descriptors
 */
class ASTTypeDescriptorFactory : public ir_types::TypeDescriptorFactory {
private:
    // Cache to avoid recreating descriptors for the same AST type
    mutable std::unordered_map<const ast::Type*, std::unique_ptr<ir_types::TypeDescriptor>> descriptor_cache_;
    
public:
    std::unique_ptr<ir_types::TypeDescriptor> create_descriptor(const ast::Type& ast_type) override;
    
private:
    std::unique_ptr<ir_types::TypeDescriptor> create_descriptor_impl(const ast::Type& ast_type);
};