#include "dominance_frontier.h"
#include "../mo_debug.h"
#include <algorithm>
#include <sstream>

namespace analysis {

// Static member definition
const std::unordered_set<BasicBlock*> DominanceFrontier::empty_set_;

DominanceFrontier::DominanceFrontier(Function& function, DominatorTree& dom_tree)
    : function_(&function), dom_tree_(&dom_tree) {
    computeDominanceFrontiers();
}

void DominanceFrontier::computeDominanceFrontiers() {
    // Standard dominance frontier algorithm:
    // 1. Compute local dominance frontier
    // 2. Compute up dominance frontier
    
    // Initialize empty sets for all blocks
    for (auto& bb : *function_) {
        df_[bb.get()]; // Creates empty set
    }
    
    computeLocalDF();
    computeUpDF();
    
    MO_DEBUG("DominanceFrontier computed for function with %zu blocks", 
             function_->end() - function_->begin());
}

void DominanceFrontier::computeLocalDF() {
    // For each block X, add to DF_local[X] all successors Y of X such that
    // X does not strictly dominate Y
    
    for (auto& bb : *function_) {
        BasicBlock* X = bb.get();
        
        for (BasicBlock* Y : X->successors()) {
            // X does not strictly dominate Y if:
            // - X == Y (X doesn't strictly dominate itself), or
            // - idom(Y) != X (X is not the immediate dominator of Y)
            BasicBlock* idom_Y = dom_tree_->getImmediateDominator(Y);
            
            if (X == Y || idom_Y != X) {
                df_[X].insert(Y);
                MO_DEBUG("Local DF: BB %s -> BB %s", X->name().c_str(), Y->name().c_str());
            }
        }
    }
}

void DominanceFrontier::computeUpDF() {
    // Process nodes in reverse topological order of the dominator tree
    // For each node X, for each node Z dominated by X:
    // - Add to DF[X] all nodes in DF[Z] that are not strictly dominated by X
    
    std::vector<BasicBlock*> post_order;
    std::unordered_set<BasicBlock*> visited;
    
    // Get all blocks in post-order of dominator tree
    std::function<void(BasicBlock*)> postOrderTraversal = [&](BasicBlock* node) {
        if (visited.count(node)) return;
        visited.insert(node);
        
        // Visit all dominated children first
        for (auto& bb : *function_) {
            BasicBlock* child = bb.get();
            if (dom_tree_->getImmediateDominator(child) == node) {
                postOrderTraversal(child);
            }
        }
        
        post_order.push_back(node);
    };
    
    postOrderTraversal(dom_tree_->getEntryBlock());
    
    // Process in reverse post-order (children before parents)
    for (auto it = post_order.rbegin(); it != post_order.rend(); ++it) {
        BasicBlock* X = *it;
        
        // Find all nodes dominated by X
        for (auto& bb : *function_) {
            BasicBlock* Z = bb.get();
            if (Z != X && dom_tree_->dominates(X, Z)) {
                // For each node in DF[Z], add to DF[X] if X doesn't strictly dominate it
                for (BasicBlock* Y : df_[Z]) {
                    if (!dom_tree_->dominates(X, Y) || X == Y) {
                        df_[X].insert(Y);
                        MO_DEBUG("Up DF: BB %s -> BB %s (via BB %s)", 
                                X->name().c_str(), Y->name().c_str(), Z->name().c_str());
                    }
                }
            }
        }
    }
}

const std::unordered_set<BasicBlock*>& DominanceFrontier::getDominanceFrontier(BasicBlock* bb) const {
    auto it = df_.find(bb);
    if (it == df_.end()) {
        return empty_set_;
    }
    return it->second;
}

bool DominanceFrontier::isInDominanceFrontier(BasicBlock* X, BasicBlock* Y) const {
    const auto& df_set = getDominanceFrontier(X);
    return df_set.count(Y) > 0;
}

std::string DominanceFrontier::toString() const {
    std::ostringstream oss;
    oss << "Dominance Frontiers:\n";
    
    for (auto& bb : *function_) {
        BasicBlock* block = bb.get();
        const auto& df_set = getDominanceFrontier(block);
        
        oss << "  DF(BB " << block->name() << ") = { ";
        bool first = true;
        for (BasicBlock* frontier_node : df_set) {
            if (!first) oss << ", ";
            oss << "BB " << frontier_node->name();
            first = false;
        }
        oss << " }\n";
    }
    
    return oss.str();
}

bool DominanceFrontier::verify() const {
    // Verify the dominance frontier property:
    // Y is in DF[X] iff X dominates a predecessor of Y but X does not strictly dominate Y
    
    for (auto& bb : *function_) {
        BasicBlock* X = bb.get();
        const auto& df_set = getDominanceFrontier(X);
        
        for (BasicBlock* Y : df_set) {
            // Check that X dominates at least one predecessor of Y
            bool dominates_pred = false;
            for (BasicBlock* pred : Y->predecessors()) {
                if (dom_tree_->dominates(X, pred)) {
                    dominates_pred = true;
                    break;
                }
            }
            
            if (!dominates_pred) {
                MO_DEBUG("Verification failed: BB %s in DF[%s] but %s doesn't dominate any predecessor of %s",
                         Y->name().c_str(), X->name().c_str(), X->name().c_str(), Y->name().c_str());
                return false;
            }
            
            // Check that X does not strictly dominate Y
            if (dom_tree_->dominates(X, Y) && X != Y) {
                MO_DEBUG("Verification failed: BB %s in DF[%s] but %s strictly dominates %s",
                         Y->name().c_str(), X->name().c_str(), X->name().c_str(), Y->name().c_str());
                return false;
            }
        }
        
        // Check the reverse: for each Y, if X dominates a predecessor of Y but
        // doesn't strictly dominate Y, then Y should be in DF[X]
        for (auto& bb2 : *function_) {
            BasicBlock* Y = bb2.get();
            if (Y == X) continue;
            
            bool dominates_pred = false;
            for (BasicBlock* pred : Y->predecessors()) {
                if (dom_tree_->dominates(X, pred)) {
                    dominates_pred = true;
                    break;
                }
            }
            
            bool strictly_dominates = dom_tree_->dominates(X, Y) && X != Y;
            
            if (dominates_pred && !strictly_dominates) {
                if (df_set.count(Y) == 0) {
                    MO_DEBUG("Verification failed: BB %s should be in DF[%s] but isn't",
                             Y->name().c_str(), X->name().c_str());
                    return false;
                }
            }
        }
    }
    
    return true;
}

} // namespace analysis