#include "target_machine.h"
#include "riscv_target_machine.h"
#include "arm64_target_machine.h"
#include <stdexcept>
#include <algorithm>

std::unique_ptr<TargetMachine> TargetMachineRegistry::createTargetMachine(TargetType target_type) {
    switch (target_type) {
        case TargetType::RISCV64:
            return std::make_unique<RISCVTargetMachine>(RISCV::ABIVersion::LP64D);
        
        case TargetType::ARM64:
            return std::make_unique<ARM64TargetMachine>(ARM64::ABIVersion::DARWIN);
        
        default:
            throw std::runtime_error("Unsupported target type");
    }
}

TargetMachineRegistry::TargetType TargetMachineRegistry::parseTargetString(const std::string& target_str) {
    std::string target_lower = target_str;
    std::transform(target_lower.begin(), target_lower.end(), target_lower.begin(), ::tolower);
    
    if (target_lower == "riscv64" || target_lower == "riscv") {
        return TargetType::RISCV64;
    } else if (target_lower == "arm64" || target_lower == "aarch64") {
        return TargetType::ARM64;
    } else {
        throw std::runtime_error("Unknown target architecture: " + target_str);
    }
}

std::vector<std::string> TargetMachineRegistry::getSupportedTargets() {
    return {"riscv64", "arm64"};
}