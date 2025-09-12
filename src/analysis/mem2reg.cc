#include "mem2reg.h"
#include "../mo_debug.h"
#include <algorithm>
#include <queue>

namespace analysis {

Mem2RegPass::Mem2RegPass(Function& function) 
    : function_(&function), builder_(function.parent_module()) {
    // Build analysis passes
    dom_tree_ = std::make_unique<DominatorTree>(function);
    dom_frontier_ = std::make_unique<DominanceFrontier>(function, *dom_tree_);
}

bool Mem2RegPass::run() {
    MO_DEBUG("Starting Mem2Reg pass on function %s", function_->name().c_str());
    
    // Step 0: Analyze allocas to find promotable ones
    analyzeAllocas();
    
    if (promotable_allocas_.empty()) {
        MO_DEBUG("No promotable allocas found");
        return false;
    }
    
    MO_DEBUG("Found %zu promotable allocas", promotable_allocas_.size());
    
    // Step 1: Insert PHI nodes
    insertPhiNodes();
    
    // Step 2: Rename variables
    renameVariables();
    
    // Step 3: Clean up
    cleanup();
    
    MO_DEBUG("Mem2Reg completed: promoted %zu allocas, eliminated %zu loads, %zu stores, inserted %zu PHIs",
             stats_.num_allocas_promoted, stats_.num_loads_eliminated, 
             stats_.num_stores_eliminated, stats_.num_phis_inserted);
    
    return true;
}

void Mem2RegPass::analyzeAllocas() {
    // Find all allocas and classify them
    for (auto& bb : *function_) {
        for (auto& inst : *bb) {
            if (auto* alloca = dynamic_cast<AllocaInst*>(&inst)) {
                if (isPromotableAlloca(alloca)) {
                    promotable_allocas_.insert(alloca);
                    
                    // Initialize maps for this alloca
                    alloca_loads_[alloca] = {};
                    alloca_stores_[alloca] = {};
                    alloca_phi_map_[alloca] = {};
                }
            }
        }
    }
    
    // Find all loads and stores for promotable allocas
    for (auto& bb : *function_) {
        for (auto& inst : *bb) {
            if (auto* load = dynamic_cast<LoadInst*>(&inst)) {
                if (auto* alloca = dynamic_cast<AllocaInst*>(load->pointer())) {
                    if (promotable_allocas_.count(alloca)) {
                        alloca_loads_[alloca].push_back(load);
                    }
                }
            } else if (auto* store = dynamic_cast<StoreInst*>(&inst)) {
                if (auto* alloca = dynamic_cast<AllocaInst*>(store->pointer())) {
                    if (promotable_allocas_.count(alloca)) {
                        alloca_stores_[alloca].push_back(store);
                    }
                }
            }
        }
    }
}

bool Mem2RegPass::isPromotableAlloca(AllocaInst* alloca) {
    // Check if the alloca is used only in loads, stores, and debug intrinsics
    // We also need to ensure it's not address-taken
    
    for (auto* user : alloca->users()) {
        if (auto* load = dynamic_cast<LoadInst*>(user)) {
            // Loads are fine
            continue;
        } else if (auto* store = dynamic_cast<StoreInst*>(user)) {
            // Stores are fine as long as the alloca is the destination, not the value
            if (store->pointer() == alloca) {
                continue;
            } else {
                // The alloca is being stored as a value - address taken
                return false;
            }
        } else {
            // Any other use makes it non-promotable (address taken)
            return false;
        }
    }
    
    return true;
}

void Mem2RegPass::insertPhiNodes() {
    // For each promotable alloca, insert PHI nodes at dominance frontier points
    
    for (AllocaInst* alloca : promotable_allocas_) {
        // Collect all basic blocks that have stores to this alloca
        std::unordered_set<BasicBlock*> def_blocks;
        for (StoreInst* store : alloca_stores_[alloca]) {
            def_blocks.insert(store->parent());
        }
        
        // Use a worklist algorithm to insert PHI nodes
        std::queue<BasicBlock*> work_list;
        std::unordered_set<BasicBlock*> phi_inserted;
        
        // Initialize worklist with definition blocks
        for (BasicBlock* def_block : def_blocks) {
            work_list.push(def_block);
        }
        
        while (!work_list.empty()) {
            BasicBlock* def_block = work_list.front();
            work_list.pop();
            
            // For each block in the dominance frontier of def_block
            const auto& df_set = dom_frontier_->getDominanceFrontier(def_block);
            for (BasicBlock* frontier_block : df_set) {
                // If we haven't already inserted a PHI node for this alloca in this block
                if (phi_inserted.find(frontier_block) == phi_inserted.end()) {
                    // Insert PHI node
                    Type* alloca_type = alloca->allocated_type();
                    builder_.set_insert_point(frontier_block);
                    PhiInst* phi = builder_.create_phi(alloca_type, alloca->name() + ".phi");
                    
                    // Note: PHI nodes are automatically placed at the beginning when created
                    
                    alloca_phi_map_[alloca][frontier_block] = phi;
                    phi_inserted.insert(frontier_block);
                    stats_.num_phis_inserted++;
                    
                    // Add this block to the worklist if it wasn't already a def block
                    if (def_blocks.find(frontier_block) == def_blocks.end()) {
                        work_list.push(frontier_block);
                    }
                    
                    MO_DEBUG("Inserted PHI for %s in block %s", 
                             alloca->name().c_str(), frontier_block->name().c_str());
                }
            }
        }
    }
}

void Mem2RegPass::renameVariables() {
    // Initialize value stacks for all promotable allocas
    for (AllocaInst* alloca : promotable_allocas_) {
        // Push an undefined value as the initial value
        // In a more complete implementation, we might want to handle this differently
        value_stacks_[alloca] = std::stack<Value*>();
        // For now, we'll handle uninitialized reads during the traversal
    }
    
    // Start the renaming process from the entry block
    renameInBlock(dom_tree_->getEntryBlock());
}

void Mem2RegPass::renameInBlock(BasicBlock* block) {
    // Keep track of values we push in this block so we can pop them later
    std::vector<std::pair<AllocaInst*, bool>> stack_changes;
    
    // Process PHI nodes first - they need to be filled by predecessors
    for (auto& inst : *block) {
        if (auto* phi = dynamic_cast<PhiInst*>(&inst)) {
            // Find which alloca this PHI corresponds to
            for (AllocaInst* alloca : promotable_allocas_) {
                if (alloca_phi_map_[alloca].count(block) && 
                    alloca_phi_map_[alloca][block] == phi) {
                    // This PHI defines a new value for this alloca
                    setCurrentValue(alloca, phi);
                    stack_changes.push_back({alloca, true});
                    break;
                }
            }
        } else {
            break; // PHI nodes must be at the beginning of a block
        }
    }
    
    // Process regular instructions
    for (auto& inst : *block) {
        if (auto* load = dynamic_cast<LoadInst*>(&inst)) {
            if (auto* alloca = dynamic_cast<AllocaInst*>(load->pointer())) {
                if (promotable_allocas_.count(alloca)) {
                    // Replace load with current value
                    Value* current_val = getCurrentValue(alloca);
                    if (current_val) {
                        // Replace all uses of this load with current_val
                        // Manually iterate through users since there's no replace_all_uses_with
                        for (User* user : load->users()) {
                            for (unsigned i = 0; i < user->operands().size(); ++i) {
                                if (user->operand(i) == load) {
                                    user->set_operand(i, current_val);
                                }
                            }
                        }
                        to_delete_.push_back(load);
                        stats_.num_loads_eliminated++;
                    }
                }
            }
        } else if (auto* store = dynamic_cast<StoreInst*>(&inst)) {
            if (auto* alloca = dynamic_cast<AllocaInst*>(store->pointer())) {
                if (promotable_allocas_.count(alloca)) {
                    // Update current value
                    setCurrentValue(alloca, store->value());
                    stack_changes.push_back({alloca, true});
                    to_delete_.push_back(store);
                    stats_.num_stores_eliminated++;
                }
            }
        }
    }
    
    // Fill PHI node operands in successor blocks
    for (BasicBlock* successor : block->successors()) {
        for (AllocaInst* alloca : promotable_allocas_) {
            if (alloca_phi_map_[alloca].count(successor)) {
                PhiInst* phi = alloca_phi_map_[alloca][successor];
                Value* current_val = getCurrentValue(alloca);
                if (current_val) {
                    phi->add_incoming(current_val, block);
                }
            }
        }
    }
    
    // Recursively process dominated blocks
    for (auto& bb : *function_) {
        BasicBlock* child = bb.get();
        if (dom_tree_->getImmediateDominator(child) == block) {
            renameInBlock(child);
        }
    }
    
    // Pop values we pushed in this block
    for (auto it = stack_changes.rbegin(); it != stack_changes.rend(); ++it) {
        AllocaInst* alloca = it->first;
        if (it->second && !value_stacks_[alloca].empty()) {
            value_stacks_[alloca].pop();
        }
    }
}

void Mem2RegPass::cleanup() {
    // For now, just clear the use lists of promoted instructions
    // TODO: Properly remove instructions from basic block linked list
    // This requires access to private members of BasicBlock/Instruction
    
    for (Instruction* inst : to_delete_) {
        // Clear operands to break use-def chains
        for (unsigned i = 0; i < inst->operands().size(); ++i) {
            inst->set_operand(i, nullptr);
        }
    }
    to_delete_.clear();
    
    // Similarly for allocas
    for (AllocaInst* alloca : promotable_allocas_) {
        for (unsigned i = 0; i < alloca->operands().size(); ++i) {
            alloca->set_operand(i, nullptr);
        }
        stats_.num_allocas_promoted++;
    }
}

Value* Mem2RegPass::getCurrentValue(AllocaInst* alloca) {
    if (value_stacks_[alloca].empty()) {
        // Uninitialized read - return a zero constant for now
        // In a real implementation, this should be undef
        Type* alloca_type = alloca->allocated_type();
        if (alloca_type->is_integer()) {
            return builder_.get_int32(0); // Simplified: assume all integers are i32
        } else {
            // For other types, just return nullptr for now
            return nullptr;
        }
    }
    return value_stacks_[alloca].top();
}

void Mem2RegPass::setCurrentValue(AllocaInst* alloca, Value* value) {
    value_stacks_[alloca].push(value);
}

} // namespace analysis