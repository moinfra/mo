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
                MO_DEBUG("Failed to allocate register for vreg %u, attempting to spill.", current_interval.parent()->vreg());
                // 3. 需要溢出处理
                LiveRange *spill_candidate = choose_register_to_spill(current_interval.start());
                if (spill_candidate)
                {
                    MO_DEBUG("Spilling candidate found: vreg %u", spill_candidate->vreg());
                    spill_live_range(spill_candidate);
                    if (allocate_register_for(current_interval.parent()))
                    {
                        MO_DEBUG("Successfully allocated register for vreg %u after spilling.", current_interval.parent()->vreg());
                        active_.push(current_interval.parent());
                    }
                    else
                    {
                        MO_DEBUG("Failed to allocate register even after spilling.");
                        result.successful = false;
                        result.error_message = "Failed to allocate even after spilling";
                        return result;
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
    return active_.top();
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