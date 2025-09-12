#include "dominator_tree.h"
#include "../mo_debug.h"
#include <algorithm>
#include <sstream>

namespace analysis {

DominatorTree::DominatorTree(Function& function) 
    : function_(&function), entry_block_(function.entry_block()) {
    computeDominators();
}

void DominatorTree::computeDominators() {
    // Cooper, Harvey, Kennedy algorithm for computing dominators
    // "A Simple, Fast Dominance Algorithm"
    
    std::vector<BasicBlock*> rpo;
    computeRPO(rpo);
    
    if (rpo.empty()) return;
    
    // Create mapping from BB to RPO number
    std::unordered_map<BasicBlock*, int> rpo_number;
    for (int i = 0; i < rpo.size(); ++i) {
        rpo_number[rpo[i]] = i;
    }
    
    // Initialize: entry node's idom is itself
    idom_[entry_block_] = entry_block_;
    
    // Initialize all other nodes to undefined
    for (auto& bb : *function_) {
        if (bb.get() != entry_block_) {
            idom_[bb.get()] = nullptr;
        }
    }
    
    bool changed = true;
    while (changed) {
        changed = false;
        
        // Process nodes in reverse post-order (skip entry)
        for (int i = 1; i < rpo.size(); ++i) {
            BasicBlock* bb = rpo[i];
            
            // Find the first processed predecessor
            BasicBlock* new_idom = nullptr;
            for (BasicBlock* pred : bb->predecessors()) {
                if (idom_.count(pred) && idom_[pred] != nullptr) {
                    new_idom = pred;
                    break;
                }
            }
            
            if (new_idom == nullptr) continue;
            
            // For all other predecessors
            for (BasicBlock* pred : bb->predecessors()) {
                if (pred != new_idom && idom_.count(pred) && idom_[pred] != nullptr) {
                    new_idom = intersect(pred, new_idom, rpo_number);
                }
            }
            
            if (idom_[bb] != new_idom) {
                idom_[bb] = new_idom;
                changed = true;
            }
        }
    }
    
    // Build dominator sets for easier queries
    buildDominatorSets();
    
    MO_DEBUG("DominatorTree computed for function with %zu blocks", function_->end() - function_->begin());
}

BasicBlock* DominatorTree::intersect(BasicBlock* finger1, BasicBlock* finger2,
                                     const std::unordered_map<BasicBlock*, int>& rpo_number) const {
    while (finger1 != finger2) {
        while (rpo_number.at(finger1) > rpo_number.at(finger2)) {
            finger1 = idom_.at(finger1);
        }
        while (rpo_number.at(finger2) > rpo_number.at(finger1)) {
            finger2 = idom_.at(finger2);
        }
    }
    return finger1;
}

void DominatorTree::computeRPO(std::vector<BasicBlock*>& rpo) const {
    std::unordered_set<BasicBlock*> visited;
    dfsRPO(entry_block_, visited, rpo);
    std::reverse(rpo.begin(), rpo.end()); // Reverse to get post-order
}

void DominatorTree::dfsRPO(BasicBlock* bb, std::unordered_set<BasicBlock*>& visited,
                           std::vector<BasicBlock*>& rpo) const {
    if (visited.count(bb)) return;
    
    visited.insert(bb);
    
    for (BasicBlock* successor : bb->successors()) {
        dfsRPO(successor, visited, rpo);
    }
    
    rpo.push_back(bb);
}

void DominatorTree::buildDominatorSets() {
    // Build dominator sets by walking up the idom tree
    for (auto& bb : *function_) {
        BasicBlock* current = bb.get();
        std::unordered_set<BasicBlock*>& dom_set = dom_set_[current];
        
        // Every block dominates itself
        dom_set.insert(current);
        
        // Walk up the dominator tree
        BasicBlock* idom = idom_[current];
        while (idom != nullptr && idom != current) {
            dom_set.insert(idom);
            current = idom;
            idom = idom_[current];
        }
    }
}

bool DominatorTree::dominates(BasicBlock* A, BasicBlock* B) const {
    if (A == B) return true;
    
    auto it = dom_set_.find(B);
    if (it == dom_set_.end()) return false;
    
    return it->second.count(A) > 0;
}

BasicBlock* DominatorTree::getImmediateDominator(BasicBlock* bb) const {
    auto it = idom_.find(bb);
    if (it == idom_.end()) return nullptr;
    
    BasicBlock* idom = it->second;
    return (idom == bb) ? nullptr : idom; // Entry block has itself as idom, return nullptr
}

std::vector<BasicBlock*> DominatorTree::getDominatedBlocks(BasicBlock* dominator) const {
    std::vector<BasicBlock*> dominated;
    
    for (auto& bb : *function_) {
        if (dominates(dominator, bb.get()) && bb.get() != dominator) {
            dominated.push_back(bb.get());
        }
    }
    
    return dominated;
}

std::string DominatorTree::toString() const {
    std::ostringstream oss;
    oss << "Dominator Tree:\n";
    
    for (auto& bb : *function_) {
        BasicBlock* block = bb.get();
        BasicBlock* idom = getImmediateDominator(block);
        
        oss << "  BB " << block->name();
        if (idom) {
            oss << " -> idom: BB " << idom->name();
        } else {
            oss << " -> idom: <entry>";
        }
        oss << "\n";
        
        // Show dominated blocks
        auto dominated = getDominatedBlocks(block);
        if (!dominated.empty()) {
            oss << "    dominates: ";
            for (size_t i = 0; i < dominated.size(); ++i) {
                if (i > 0) oss << ", ";
                oss << "BB " << dominated[i]->name();
            }
            oss << "\n";
        }
    }
    
    return oss.str();
}

bool DominatorTree::verify() const {
    // Verify that each block (except entry) has an immediate dominator
    for (auto& bb : *function_) {
        BasicBlock* block = bb.get();
        if (block == entry_block_) continue;
        
        BasicBlock* idom = getImmediateDominator(block);
        if (!idom) {
            MO_DEBUG("Verification failed: Block %s has no immediate dominator", 
                     block->name().c_str());
            return false;
        }
        
        // Verify idom actually dominates this block
        if (!dominates(idom, block)) {
            MO_DEBUG("Verification failed: idom %s does not dominate %s",
                     idom->name().c_str(), block->name().c_str());
            return false;
        }
    }
    
    // Verify entry block dominates all blocks
    for (auto& bb : *function_) {
        if (!dominates(entry_block_, bb.get())) {
            MO_DEBUG("Verification failed: Entry block does not dominate %s",
                     bb->name().c_str());
            return false;
        }
    }
    
    return true;
}

} // namespace analysis