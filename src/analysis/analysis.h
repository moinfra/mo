// analysis.h - Modern Pass System Analysis Framework
#pragma once

#include <memory>
#include <unordered_map>
#include <typeindex>
#include <vector>

// Forward declarations
class Function;
class Module;
class FunctionAnalysisManager;
class ModuleAnalysisManager;

//===----------------------------------------------------------------------===//
// Core Analysis Infrastructure
//===----------------------------------------------------------------------===//

/// Base class for all analysis results. Provides common interface.
class AnalysisResult {
public:
    virtual ~AnalysisResult() = default;
};

/// Type-safe key for analysis identification and caching
using AnalysisKey = const void*;

/// Template function to get unique key for each analysis type
template <typename T>
AnalysisKey getAnalysisKey() {
    static char key;
    return &key;
}

//===----------------------------------------------------------------------===//
// Analysis Interfaces
//===----------------------------------------------------------------------===//

/// Interface for function-level analyses
class FunctionAnalysis {
public:
    virtual ~FunctionAnalysis() = default;
    
    /// Run the analysis on the given function
    virtual std::unique_ptr<AnalysisResult> run(const Function& F, 
                                               FunctionAnalysisManager& FAM) = 0;
};

/// Interface for module-level analyses  
class ModuleAnalysis {
public:
    virtual ~ModuleAnalysis() = default;
    
    /// Run the analysis on the given module
    virtual std::unique_ptr<AnalysisResult> run(const Module& M,
                                               ModuleAnalysisManager& MAM) = 0;
};

//===----------------------------------------------------------------------===//
// Analysis Managers
//===----------------------------------------------------------------------===//

/// Manages function-level analyses with caching and dependency resolution
class FunctionAnalysisManager {
private:
    /// Cache for analysis results
    std::unordered_map<AnalysisKey, std::unique_ptr<AnalysisResult>> analysis_cache_;
    
    /// Registry of available analyses
    std::unordered_map<AnalysisKey, std::unique_ptr<FunctionAnalysis>> analysis_registry_;
    
    /// Reference to module analysis manager for cross-layer queries
    ModuleAnalysisManager& module_am_;

public:
    explicit FunctionAnalysisManager(ModuleAnalysisManager& MAM) 
        : module_am_(MAM) {}
    
    /// Register an analysis for future use
    template <typename AnalysisT, typename ResultT>
    void registerAnalysis(std::unique_ptr<AnalysisT> analysis) {
        static_assert(std::is_base_of_v<FunctionAnalysis, AnalysisT>, 
                     "Analysis must derive from FunctionAnalysis");
        static_assert(std::is_base_of_v<AnalysisResult, ResultT>,
                     "Result must derive from AnalysisResult");
        
        AnalysisKey key = getAnalysisKey<ResultT>();
        analysis_registry_[key] = std::move(analysis);
    }
    
    /// Get analysis result, running it if necessary
    template <typename ResultT>
    const ResultT& getResult(const Function& F) {
        AnalysisKey key = getAnalysisKey<ResultT>();
        
        // Check cache first
        auto cache_it = analysis_cache_.find(key);
        if (cache_it != analysis_cache_.end()) {
            return static_cast<const ResultT&>(*cache_it->second);
        }
        
        // Find and run the analysis
        auto registry_it = analysis_registry_.find(key);
        if (registry_it == analysis_registry_.end()) {
            throw std::runtime_error("Analysis not registered");
        }
        
        auto result = registry_it->second->run(F, *this);
        const ResultT& typed_result = static_cast<const ResultT&>(*result);
        analysis_cache_[key] = std::move(result);
        
        return typed_result;
    }
    
    /// Invalidate analysis results (called when IR is modified)
    void invalidate(const Function& F) {
        analysis_cache_.clear();
    }
    
    /// Get reference to module analysis manager
    ModuleAnalysisManager& getModuleAnalysisManager() {
        return module_am_;
    }
};

/// Manages module-level analyses with caching
class ModuleAnalysisManager {
private:
    /// Cache for analysis results
    std::unordered_map<AnalysisKey, std::unique_ptr<AnalysisResult>> analysis_cache_;
    
    /// Registry of available analyses
    std::unordered_map<AnalysisKey, std::unique_ptr<ModuleAnalysis>> analysis_registry_;

public:
    ModuleAnalysisManager() = default;
    
    /// Register an analysis for future use
    template <typename AnalysisT, typename ResultT>
    void registerAnalysis(std::unique_ptr<AnalysisT> analysis) {
        static_assert(std::is_base_of_v<ModuleAnalysis, AnalysisT>, 
                     "Analysis must derive from ModuleAnalysis");
        static_assert(std::is_base_of_v<AnalysisResult, ResultT>,
                     "Result must derive from AnalysisResult");
        
        AnalysisKey key = getAnalysisKey<ResultT>();
        analysis_registry_[key] = std::move(analysis);
    }
    
    /// Get analysis result, running it if necessary
    template <typename ResultT>
    const ResultT& getResult(const Module& M) {
        AnalysisKey key = getAnalysisKey<ResultT>();
        
        // Check cache first
        auto cache_it = analysis_cache_.find(key);
        if (cache_it != analysis_cache_.end()) {
            return static_cast<const ResultT&>(*cache_it->second);
        }
        
        // Find and run the analysis
        auto registry_it = analysis_registry_.find(key);
        if (registry_it == analysis_registry_.end()) {
            throw std::runtime_error("Analysis not registered");
        }
        
        auto result = registry_it->second->run(M, *this);
        const ResultT& typed_result = static_cast<const ResultT&>(*result);
        analysis_cache_[key] = std::move(result);
        
        return typed_result;
    }
    
    /// Invalidate analysis results (called when IR is modified)
    void invalidate(const Module& M) {
        analysis_cache_.clear();
    }
};