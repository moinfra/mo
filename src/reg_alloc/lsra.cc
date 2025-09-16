#include "lsra.h"
#include "../lra.h"
#include "../machine.h"

void LinearScanRegisterAllocator::initialize()
{
    MO_DEBUG("Collecting initial intervals for all virtual registers.");

    // 收集所有虚拟寄存器的活跃区间
    for (auto &[reg, lr] : lra_.get_all_live_ranges())
    {
        if (MachineFunction::is_virtual_reg(reg))
        {
            for (auto &range : lr->atomized_ranges(mf_))
            {
                auto range_ptr = range.get();
                ranges_.push_back(std::move(range));
                unhandled_.push(range_ptr);
            }
        }
    }

    auto pregs = this->collect_allocatable_regs();
    MO_DEBUG("Initial available physical registers: %s", mo_join(pregs, ", ").c_str());
    
    for (unsigned preg : pregs)
    {
        phys_reg_states_[preg] = {.available = true, .assigned_range = nullptr, .last_use_pos = 0};
    }
}

RegAllocResult LinearScanRegisterAllocator::allocate_registers()
{
    MO_DEBUG("Starting register allocation.");
    initialize();
    
    if (unhandled_.empty()) {
        MO_DEBUG("No virtual registers to allocate, returning success");
        RegAllocResult result;
        result.successful = true;
        return result;
    }
    
    RegAllocResult result;
    
    while (!unhandled_.empty())
    {
        auto current_range = unhandled_.top();
        LiveInterval current_interval = current_range->atomized_interval();
        
        MO_ASSERT(current_interval.parent() == current_range, "Expected atomized interval");
        MO_DEBUG("Processing interval: [%u, %u) for vreg %u", current_interval.start(), current_interval.end(), current_interval.parent()->vreg());
        
        unhandled_.pop();

        // 1. 释放过期区间
        expire_old_intervals(current_interval.start());

        // 2. 尝试分配物理寄存器
        if (current_range->is_allocated())
        {
            MO_DEBUG("Interval for physical register, skipping.");
            active_.push(current_range);
            continue;
        }
        else 
        {
            bool allocation_success = allocate_register_for(current_range);
            
            if (allocation_success)
            {
                MO_DEBUG("Successfully allocated register for vreg %u", current_range->vreg());
                active_.push(current_range);
                continue;
            }
            else
            {
                MO_DEBUG("Failed to allocate register for vreg %u, attempting intelligent spilling with interval splitting.", current_interval.parent()->vreg());
                
                // 3. 智能溢出处理 - 使用活跃区间分裂
                LiveRange *spill_candidate = choose_best_spill_candidate(current_interval.parent(), current_interval.start());
                if (spill_candidate)
                {
                    unsigned conflict_pos = current_interval.start();
                    bool should_split_current = should_split_current_interval(current_interval.parent(), spill_candidate, conflict_pos);
                    
                    if (should_split_current)
                    {
                        MO_DEBUG("Splitting current interval (vreg %u) because candidate (vreg %u) has higher weight", 
                                current_interval.parent()->vreg(), spill_candidate->vreg());
                        
                        // 分裂当前区间：在冲突点之前结束，冲突点之后重新开始
                        auto [first_part, second_part] = split_interval_at(current_interval.parent(), conflict_pos);
                        
                        if (first_part && second_part)
                        {
                            // 第一部分立即溢出
                            spill_live_range(first_part);
                            
                            // 第二部分重新加入未处理队列，稍后再次尝试分配
                            insert_split_interval_to_unhandled(second_part);
                            
                            MO_DEBUG("Current interval split: first part [%u, %u) spilled, second part [%u, %u) re-queued",
                                    first_part->atomized_interval().start(), first_part->atomized_interval().end(),
                                    second_part->atomized_interval().start(), second_part->atomized_interval().end());
                        }
                        else
                        {
                            MO_DEBUG("Failed to split current interval, falling back to full spill");
                            spill_live_range(current_interval.parent());
                        }
                    }
                    else
                    {
                        MO_DEBUG("Splitting candidate interval (vreg %u) because current (vreg %u) has higher weight", 
                                spill_candidate->vreg(), current_interval.parent()->vreg());
                        
                        // 获取候选区间的物理寄存器
                        unsigned freed_preg = spill_candidate->preg();
                        
                        // 分裂候选区间：在冲突点分裂
                        auto [first_part, second_part] = split_interval_at(spill_candidate, conflict_pos);
                        
                        if (first_part && second_part)
                        {
                            // 第一部分继续使用物理寄存器到冲突点
                            // 第二部分溢出到栈
                            spill_live_range(second_part);
                            
                            // 释放物理寄存器并分配给当前区间
                            auto &state = phys_reg_states_[freed_preg];
                            state.available = true;
                            state.assigned_range = nullptr;
                            state.last_use_pos = 0;
                            
                            // 尝试为当前区间分配释放的寄存器
                            if (allocate_register_for(current_interval.parent()))
                            {
                                MO_DEBUG("Successfully allocated freed register %u to current interval vreg %u after splitting", 
                                        freed_preg, current_interval.parent()->vreg());
                                active_.push(current_interval.parent());
                            }
                            else
                            {
                                MO_DEBUG("Failed to allocate freed register, falling back to full spill of current");
                                spill_live_range(current_interval.parent());
                            }
                        }
                        else
                        {
                            MO_DEBUG("Failed to split candidate interval, falling back to full spill");
                            spill_live_range(spill_candidate);
                            if (allocate_register_for(current_interval.parent()))
                            {
                                active_.push(current_interval.parent());
                            }
                            else
                            {
                                result.successful = false;
                                result.error_message = "Failed to allocate even after spilling";
                                return result;
                            }
                        }
                    }
                }
                else
                {
                    MO_DEBUG("No spill candidate found.");
                    result.successful = false;
                    result.error_message = "No spill candidate found";
                    return result;
                }
            }
        }
    }

    MO_DEBUG("Register allocation completed successfully.");
    result.successful = true;
    return result;
}

void LinearScanRegisterAllocator::expire_old_intervals(unsigned current_pos)
{
    MO_DEBUG("Expiring old intervals at position %u", current_pos);
    
    while (!active_.empty())
    {
        LiveRange *lr = active_.top();
        MO_DEBUG("Checking interval for register: %d", lr->vreg());
        
        LiveInterval atomized = lr->atomized_interval();
        
        // Fixed: Use <= instead of < for proper half-open interval [start, end) handling
        bool ended = atomized.end() <= current_pos;
        
        if (ended)
        {
            // 释放物理寄存器
            MO_DEBUG("Interval for register %d has ended, freeing it.", lr->vreg());
            
            MO_ASSERT(lr->is_allocated(), "Expected physical register");
            if (lr->is_allocated())
            {
                auto &state = phys_reg_states_[lr->preg()];
                state.available = true;
                state.assigned_range = nullptr;
                state.last_use_pos = 0;
            }
            active_.pop();
        }
        else
        {
            // Since active_ is sorted by end time, if this interval hasn't ended,
            // no subsequent intervals will have ended either
            break;
        }
    }
}

LiveRange *LinearScanRegisterAllocator::choose_register_to_spill(unsigned current_pos)
{
    MO_DEBUG("Choosing register to spill at position %u", current_pos);

    MO_ASSERT(!active_.empty(), "No active live ranges");
    
    // Use the new intelligent selection method
    return choose_best_spill_candidate(nullptr, current_pos);
}

bool LinearScanRegisterAllocator::allocate_register_for(LiveRange *lr)
{
    auto vreg = lr->vreg();
    
    if (auto preg_it = vreg_to_preg_map_.find(vreg); preg_it != vreg_to_preg_map_.end())
    {
        MO_DEBUG("Register for vreg %u already assigned to preg %u", vreg, preg_it->second);
        lr->assign(preg_it->second);
        return true;
    }

    MO_ASSERT(!lr->is_allocated(), "Expected virtual register");
    MO_DEBUG("Attempting to allocate register for vreg %u", vreg);
    
    std::vector<unsigned> candidates = get_allocatable_regs(vreg);

    // 寻找最佳物理寄存器
    for (unsigned preg : candidates)
    {
        MO_DEBUG("Checking physical register: %u", preg);
        
        PhysRegState &state = phys_reg_states_[preg];
        
        if (state.available) {
            if (!has_conflict(lr, preg))
            {
                MO_DEBUG("  Allocating physical register: %u for vreg %u", preg, vreg);
                lr->assign(preg);
                assign_physical_reg(vreg, preg);
                state.available = false;
                state.assigned_range = lr;
                state.last_use_pos = lr->atomized_interval().end();

                return true;
            }
        }
        if (!state.available)
        {
            MO_DEBUG("  Not available");
        }
        if (has_conflict(lr, preg))
        {
            MO_DEBUG("  Conflict with current live range");
        }
    }
    MO_DEBUG("Failed to allocate register for vreg %u", vreg);
    return false;
}

bool LinearScanRegisterAllocator::has_conflict(LiveRange *lr, unsigned preg) const
{
    MO_DEBUG("Checking for conflicts between vreg %u and preg %u", lr->vreg(), preg);
    // 检查与物理寄存器的活跃区间冲突
    if (LiveRange *phys_lr = lra_.get_physical_live_range(preg))
    {
        bool conflicts = phys_lr->interferes_with(*lr);
        MO_DEBUG("Conflict check result: %s", conflicts ? "true" : "false");
        return conflicts;
    }
    MO_DEBUG("No physical live range found for preg %u, assuming no conflict", preg);
    return false;
}

void LinearScanRegisterAllocator::spill_live_range(LiveRange *lr)
{
    MO_ASSERT(lr->is_allocated(), "Expected physical register");
    MO_DEBUG("Spilling range of vreg %u (preg %u) - recording spill information only", 
             lr->vreg(), lr->preg());
    
    // Phase 3 - Commit 5: Modified spill strategy
    // Instead of allocating temporary registers, we only record spill information
    // The FrameLowering pass will handle the actual spill code insertion
    
    auto slot = allocate_spill_slot(lr->vreg());
    auto preg = lr->preg();

    MO_DEBUG("Freeing physical register %u, creating spill slot %d", preg, slot);

    // Update physical register state
    auto &state = phys_reg_states_[preg];
    MO_ASSERT(state.assigned_range == lr, "Expected assigned range");
    state.available = true;
    state.assigned_range = nullptr;
    state.last_use_pos = 0;

    // Mark the live range as spilled - this records the spill slot
    // but does NOT assign any temporary physical register
    lr->mark_spilled(slot);
    
    MO_DEBUG("Virtual register %u marked as spilled to slot %d", lr->vreg(), slot);
}

std::vector<unsigned> LinearScanRegisterAllocator::get_allocatable_regs(unsigned vreg) const
{
    MO_DEBUG("Getting allocatable registers for vreg %u", vreg);
    
    // Get the register class for this virtual register
    const VRegInfo& vreg_info = mf_.get_vreg_info(vreg);
    unsigned reg_class_id = vreg_info.register_class_id_;
    
    // Use target-specific allocation order
    std::vector<unsigned> pregs = tri_.get_allocation_order(reg_class_id);
    
    // If no allocation order is defined, fall back to allocatable registers list
    if (pregs.empty()) {
        pregs = tri_.get_allocatable_regs(reg_class_id);
    }
    
    // Sort by usage hotness (registers used less recently get priority)
    std::sort(pregs.begin(), pregs.end(), [&](unsigned a, unsigned b) {
        if (phys_reg_states_.count(a) == 0 || phys_reg_states_.count(b) == 0) {
            return a < b; // Simple numeric sort as fallback
        }
        return phys_reg_states_.at(a).last_use_pos < phys_reg_states_.at(b).last_use_pos; 
    });
    
    MO_DEBUG("Allocatable registers for vreg %u (reg class %u): %zu registers found", 
             vreg, reg_class_id, pregs.size());
    return pregs;
}

std::vector<unsigned> LinearScanRegisterAllocator::collect_allocatable_regs() const
{
    MO_DEBUG("Getting initial allocatable registers");
    
    std::unordered_set<unsigned> all_pregs;
    std::unordered_set<unsigned> seen_reg_classes;
    
    // Collect allocatable registers from all register classes used by live ranges
    for (const auto& [reg, lr] : lra_.get_all_live_ranges()) {
        if (MachineFunction::is_virtual_reg(reg)) {
            const VRegInfo& vreg_info = mf_.get_vreg_info(reg);
            unsigned reg_class_id = vreg_info.register_class_id_;
            
            // Only process each register class once
            if (seen_reg_classes.insert(reg_class_id).second) {
                auto class_regs = tri_.get_allocatable_regs(reg_class_id);
                all_pregs.insert(class_regs.begin(), class_regs.end());
                MO_DEBUG("Added %zu registers from register class %u", class_regs.size(), reg_class_id);
            }
        }
    }
    
    std::vector<unsigned> pregs(all_pregs.begin(), all_pregs.end());
    std::sort(pregs.begin(), pregs.end()); // Sort for consistent ordering
    
    MO_DEBUG("Initial allocatable registers: %zu registers found from %zu register classes", 
             pregs.size(), seen_reg_classes.size());
    return pregs;
}

//===----------------------------------------------------------------------===//
// Live Interval Splitting Implementation
//===----------------------------------------------------------------------===//

float LinearScanRegisterAllocator::calculate_spill_weight(LiveRange* lr, unsigned pos) const
{
    if (!lr) return 0.0f;
    
    const auto& interval = lr->atomized_interval();
    
    // Calculate interval length
    unsigned length = interval.end() - interval.start();
    if (length == 0) return 1000.0f; // Very high weight for zero-length intervals
    
    // Count uses in the interval
    unsigned use_count = lr->use_insts().size();
    unsigned def_count = lr->def_insts().size();
    
    // Base weight calculation: uses per unit length
    float base_weight = (float)(use_count + def_count) / length;
    
    // Apply distance penalty: farther intervals have lower weight
    unsigned distance_to_current = (pos > interval.start()) ? 
        (pos - interval.start()) : (interval.start() - pos);
    
    float distance_penalty = 1.0f / (1.0f + distance_to_current * 0.01f);
    
    float final_weight = base_weight * distance_penalty;
    
    MO_DEBUG("Weight for vreg %u: base=%.3f, distance_penalty=%.3f, final=%.3f", 
             lr->vreg(), base_weight, distance_penalty, final_weight);
    
    return final_weight;
}

bool LinearScanRegisterAllocator::should_split_current_interval(LiveRange* current, LiveRange* candidate, unsigned pos) const
{
    if (!current || !candidate) return false;
    
    float current_weight = calculate_spill_weight(current, pos);
    float candidate_weight = calculate_spill_weight(candidate, pos);
    
    // If current interval has much higher weight, split the candidate instead
    // If candidate has higher weight, split the current interval
    bool split_current = current_weight < candidate_weight;
    
    MO_DEBUG("Weight comparison at pos %u: current(vreg %u)=%.3f vs candidate(vreg %u)=%.3f -> %s", 
             pos, current->vreg(), current_weight, candidate->vreg(), candidate_weight,
             split_current ? "split current" : "split candidate");
             
    return split_current;
}

LiveRange* LinearScanRegisterAllocator::choose_best_spill_candidate(LiveRange* current, unsigned current_pos)
{
    if (active_.empty()) return nullptr;
    
    LiveRange* best_candidate = nullptr;
    float lowest_weight = std::numeric_limits<float>::max();
    
    // Create a temporary copy of the active queue to examine all candidates
    auto temp_active = active_;
    
    while (!temp_active.empty()) {
        LiveRange* candidate = temp_active.top();
        temp_active.pop();
        
        float weight = calculate_spill_weight(candidate, current_pos);
        
        if (weight < lowest_weight) {
            lowest_weight = weight;
            best_candidate = candidate;
        }
    }
    
    MO_DEBUG("Best spill candidate: vreg %u with weight %.3f", 
             best_candidate ? best_candidate->vreg() : 0, lowest_weight);
    
    return best_candidate;
}

std::pair<LiveRange*, LiveRange*> LinearScanRegisterAllocator::split_interval_at(LiveRange* lr, unsigned split_pos)
{
    if (!lr) return {nullptr, nullptr};
    
    const auto& original_interval = lr->atomized_interval();
    
    MO_DEBUG("Splitting interval [%u, %u) for vreg %u at position %u", 
             original_interval.start(), original_interval.end(), lr->vreg(), split_pos);
    
    // Ensure split position is within the interval
    if (split_pos <= original_interval.start() || split_pos >= original_interval.end()) {
        MO_DEBUG("Invalid split position %u for interval [%u, %u)", 
                 split_pos, original_interval.start(), original_interval.end());
        return {nullptr, nullptr};
    }
    
    // Create first part: [start, split_pos)
    auto first_part = std::make_unique<LiveRange>(lr->vreg());
    first_part->add_interval(original_interval.start(), split_pos);
    
    // Create second part: [split_pos, end) with new vreg ID
    unsigned new_vreg = next_split_vreg_id_++;
    auto second_part = std::make_unique<LiveRange>(new_vreg);  
    second_part->add_interval(split_pos, original_interval.end());
    
    // Copy relevant def/use instructions to the appropriate parts
    for (auto* def_inst : lr->def_insts()) {
        // We would need position information to properly assign def/use instructions
        // For now, we'll keep them in the first part
        // In a real implementation, we'd need to track instruction positions
        first_part->add_def_inst(original_interval.start(), def_inst);
    }
    
    for (auto* use_inst : lr->use_insts()) {
        // Similarly, assign use instructions to the first part for now
        first_part->add_use_inst(original_interval.start(), use_inst);
    }
    
    // Store the unique_ptrs and return raw pointers
    LiveRange* first_raw = first_part.get();
    LiveRange* second_raw = second_part.get();
    
    ranges_.push_back(std::move(first_part));
    ranges_.push_back(std::move(second_part));
    
    MO_DEBUG("Split successful: first part [%u, %u) vreg %u, second part [%u, %u) vreg %u",
             original_interval.start(), split_pos, lr->vreg(),
             split_pos, original_interval.end(), new_vreg);
    
    return {first_raw, second_raw};
}

void LinearScanRegisterAllocator::insert_split_interval_to_unhandled(LiveRange* split_range)
{
    if (!split_range) return;
    
    MO_DEBUG("Re-inserting split interval [%u, %u) for vreg %u into unhandled queue",
             split_range->atomized_interval().start(), 
             split_range->atomized_interval().end(),
             split_range->vreg());
    
    unhandled_.push(split_range);
}