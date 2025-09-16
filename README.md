# Mo Programming Language

**Mo** is a modern, statically-typed programming language with an advanced compiler infrastructure featuring a **modern Pass system** inspired by LLVM's New Pass Manager architecture.

## Key Features

### Language Features
- **Static Type System** with comprehensive type checking
- **Memory Safety** through modern IR design
- **Cross-Platform** compilation (RISC-V, ARM64)
- **Clean Syntax** designed for readability and productivity

### Compiler Architecture
- **Modern Pass System** - Modular, cacheable, and dependency-aware optimization framework
- **Multi-Target Backend** - RISC-V and ARM64 code generation
- **Advanced Optimizations** - SSA-form IR with mem2reg, constant folding, and more
- **Efficient Analysis Framework** - Type-safe analysis caching and invalidation
- **Extensible Pipeline** - Easy to add new analyses and transformations

## Architecture Overview

The Mo compiler implements a sophisticated 4-stage compilation pipeline:

```
Source Code → AST → Typed AST → IR → Machine Code
    ↑           ↑        ↑        ↑         ↑
  Parser   Type      IR      Pass      Code
           Checker  Generator System    Generator
```

### Modern Pass System

Our **modern Pass system** provides:
- **Two-tier architecture**: Module-level and Function-level pass managers
- **Explicit dependency management**: Analyses declare and resolve dependencies automatically  
- **Type-safe caching**: Compile-time safety with runtime efficiency
- **Seamless legacy integration**: Wrapper pattern for existing optimizations
- **LLVM-style design**: Familiar and extensible architecture

## Building Mo

### Prerequisites
- **Bazel** (build system)
- **C++17** compatible compiler
- **Python 3.x** (for scripts)

### Build Commands

```bash
# Build the complete compiler
bazel build //src:mo_compiler

# Build and test the Pass system
bazel build //src:test_new_pass_system
bazel run //src:test_new_pass_system

# Build transformation passes test  
bazel build //src:test_transformation_passes
bazel run //src:test_transformation_passes

# Build all targets
bazel build //...

# Run all tests
bazel test //tests:all
```

## Usage

### Compile Mo Programs

```bash
# Basic compilation
./bazel-bin/src/mo_compiler program.mo

# Emit IR for inspection
./bazel-bin/src/mo_compiler program.mo --emit-ir

# Target specific architecture
./bazel-bin/src/mo_compiler program.mo --target=riscv64
./bazel-bin/src/mo_compiler program.mo --target=arm64
```

### Development Tools

```bash
# AST visualization
bazel build //src:print_ast
./bazel-bin/src/print_ast program.mo

# Test specific optimizations
bazel run //src:test_mem2reg
bazel run //src:test_constant_folding
```

## Testing & Development

### Running Tests
```bash
# Run all tests
bazel test //tests:all

# Run specific test suites
bazel test //tests:lexer_test
bazel test //tests:type_checker_test

# Generate coverage reports
make coverage
```

### Pass System Testing
```bash
# Test modern Pass system infrastructure
bazel run //src:test_new_pass_system

# Test optimization pipeline
bazel run //src:test_transformation_passes

# Test individual analyses
bazel run //src:test_dominator_tree
bazel run //src:test_mem2reg
```

## Current Status

### Implemented
- **Complete lexer and parser** with comprehensive error handling
- **Advanced type system** with struct support and type inference  
- **Modern IR generation** with SSA form and type safety
- **Pass system framework** with analysis caching and dependencies
- **Core optimizations**: Mem2Reg, constant folding, dominator analysis
- **Multi-target code generation** for RISC-V and ARM64
- **Register allocation** with Linear Scan Register Allocation (LSRA)

### In Development
- Additional optimization passes (dead code elimination, loop optimizations)
- Enhanced language features (generics, modules)
- Debugging information generation
- Standard library implementation

## Architecture Documentation

The Mo compiler implements several sophisticated systems:

### Pass System
- `src/pass.h` - Core pass management framework
- `src/analysis/analysis.h` - Analysis infrastructure  
- Modern wrappers in `src/analysis/*_pass.h`

### Code Generation
- `src/targets/` - Target-specific instruction selection and emission
- `src/codegen/` - Frame lowering and calling conventions
- `src/reg_alloc/` - Register allocation algorithms

### IR System
- `src/ir.h` - Intermediate representation definitions
- `src/ir_builder.h` - IR construction utilities
- `src/ir_generator.h` - AST to IR translation

## Recent Major Improvements

**Modern Pass System Implementation** - Just completed a comprehensive refactoring that introduced:
- LLVM-style pass manager architecture
- Type-safe analysis framework with automatic caching
- Explicit dependency resolution between analyses  
- Seamless integration with existing optimizations
- Extensible pipeline for future enhancements

This modernization significantly improves compiler maintainability, performance, and extensibility.

## Contributing

Mo is an active research and development project. The modern Pass system provides an excellent foundation for implementing new analyses and optimizations.

## License

Open source - details in LICENSE file.

---

*Mo: A modern programming language with a sophisticated compiler architecture*
