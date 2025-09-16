// pass.h - Modern Pass System Core Framework
#pragma once

#include "analysis/analysis.h"
#include <memory>
#include <vector>
#include <type_traits>

// Forward declarations
class Function;
class Module;

//===----------------------------------------------------------------------===//
// Pass Interfaces
//===----------------------------------------------------------------------===//

/// Interface for function-level transformation passes
class FunctionPass {
public:
    virtual ~FunctionPass() = default;
    
    /// Run the pass on the given function
    /// @returns true if the IR was modified, false otherwise
    virtual bool run(Function& F, FunctionAnalysisManager& FAM) = 0;
};

/// Interface for module-level transformation passes
class ModulePass {
public:
    virtual ~ModulePass() = default;
    
    /// Run the pass on the given module
    /// @returns true if the IR was modified, false otherwise
    virtual bool run(Module& M, ModuleAnalysisManager& MAM) = 0;
};

//===----------------------------------------------------------------------===//
// Pass Managers
//===----------------------------------------------------------------------===//

/// Base class for all pass managers
class PassManagerBase {
protected:
    /// Track whether any pass has modified the IR
    bool modified_ = false;
    
public:
    virtual ~PassManagerBase() = default;
    
    /// Returns true if any pass modified the IR during the last run
    bool wasModified() const { return modified_; }
};

/// Manages and executes function-level passes
class FunctionPassManager : public PassManagerBase {
private:
    /// List of function passes to execute
    std::vector<std::unique_ptr<FunctionPass>> passes_;
    
    /// Reference to function analysis manager
    FunctionAnalysisManager& fam_;

public:
    explicit FunctionPassManager(FunctionAnalysisManager& FAM) : fam_(FAM) {}
    
    /// Add a function pass to the pipeline
    void add(std::unique_ptr<FunctionPass> pass) {
        passes_.push_back(std::move(pass));
    }
    
    /// Add a function pass to the pipeline (template version)
    template <typename PassT, typename... Args>
    void addPass(Args&&... args) {
        static_assert(std::is_base_of_v<FunctionPass, PassT>, 
                     "Pass must derive from FunctionPass");
        add(std::make_unique<PassT>(std::forward<Args>(args)...));
    }
    
    /// Run all passes on the given function
    bool run(Function& F) {
        modified_ = false;
        
        for (auto& pass : passes_) {
            bool pass_modified = pass->run(F, fam_);
            
            if (pass_modified) {
                modified_ = true;
                // Invalidate analyses since IR was modified
                fam_.invalidate(F);
            }
        }
        
        return modified_;
    }
    
    /// Get the number of passes in this manager
    size_t size() const { return passes_.size(); }
    
    /// Check if the pipeline is empty
    bool empty() const { return passes_.empty(); }
};

/// Manages and executes module-level passes and function pass managers
class ModulePassManager : public PassManagerBase {
public:
    /// Base class for module-level pipeline components
    class PipelineElement {
    public:
        virtual ~PipelineElement() = default;
        virtual bool run(Module& M, ModuleAnalysisManager& MAM) = 0;
    };
    
private:
    /// Module pass wrapper
    class ModulePassWrapper : public PipelineElement {
        std::unique_ptr<ModulePass> pass_;
        
    public:
        explicit ModulePassWrapper(std::unique_ptr<ModulePass> pass) 
            : pass_(std::move(pass)) {}
        
        bool run(Module& M, ModuleAnalysisManager& MAM) override {
            return pass_->run(M, MAM);
        }
    };
    
    /// Function pass manager wrapper
    class FunctionPassManagerWrapper : public PipelineElement {
        std::unique_ptr<FunctionPassManager> fpm_;
        
    public:
        explicit FunctionPassManagerWrapper(std::unique_ptr<FunctionPassManager> fpm)
            : fpm_(std::move(fpm)) {}
        
        bool run(Module& M, ModuleAnalysisManager& MAM) override;
    };
    
    /// Pipeline elements (module passes and function pass managers)
    std::vector<std::unique_ptr<PipelineElement>> pipeline_;
    
    /// Reference to module analysis manager
    ModuleAnalysisManager& mam_;

public:
    explicit ModulePassManager(ModuleAnalysisManager& MAM) : mam_(MAM) {}
    
    /// Add a module pass to the pipeline
    void add(std::unique_ptr<ModulePass> pass) {
        pipeline_.push_back(std::make_unique<ModulePassWrapper>(std::move(pass)));
    }
    
    /// Add a module pass to the pipeline (template version)
    template <typename PassT, typename... Args>
    void addPass(Args&&... args) {
        static_assert(std::is_base_of_v<ModulePass, PassT>, 
                     "Pass must derive from ModulePass");
        add(std::make_unique<PassT>(std::forward<Args>(args)...));
    }
    
    /// Add a function pass manager to the pipeline
    void add(std::unique_ptr<FunctionPassManager> fpm) {
        pipeline_.push_back(std::make_unique<FunctionPassManagerWrapper>(std::move(fpm)));
    }
    
    /// Run the entire pipeline on the given module
    bool run(Module& M) {
        modified_ = false;
        
        for (auto& element : pipeline_) {
            bool element_modified = element->run(M, mam_);
            
            if (element_modified) {
                modified_ = true;
                // Invalidate module analyses since IR was modified
                mam_.invalidate(M);
            }
        }
        
        return modified_;
    }
    
    /// Get the number of pipeline elements
    size_t size() const { return pipeline_.size(); }
    
    /// Check if the pipeline is empty
    bool empty() const { return pipeline_.empty(); }
};

//===----------------------------------------------------------------------===//
// Helper Functions for Pass Pipeline Construction
//===----------------------------------------------------------------------===//

/// Create a basic optimization pipeline
std::unique_ptr<ModulePassManager> createBasicOptimizationPipeline(
    ModuleAnalysisManager& MAM, FunctionAnalysisManager& FAM);

/// Create a function pass manager with common optimizations
std::unique_ptr<FunctionPassManager> createBasicFunctionPipeline(
    FunctionAnalysisManager& FAM);